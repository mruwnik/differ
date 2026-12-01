(ns differ.sessions
  "Session management logic.

   Pure functions operate on session data.
   Impure functions (ending in !) persist to database.

   Session types:
   - Local: repo-path + branch, session-id = local:<hash>
   - GitHub: owner/repo + PR number, session-id = github:<owner>/<repo>:<pr-number>"
  (:require [differ.db :as db]
            [differ.git :as git]
            [differ.util :as util]
            [differ.schema :as schema]
            [differ.config :as config]
            [differ.backend.protocol :as proto]
            [differ.backend.local :as local]
            [differ.backend.github :as github]
            [differ.github-oauth :as github-oauth]
            [differ.github-api :as gh-api]
            [clojure.set :as set]
            [clojure.string :as str]
            ["fs" :as fs]
            ["path" :as path]))

;; Forward declarations for functions used before definition
(declare try-tokens-sequentially)

;; ============================================================================
;; Session Type Detection
;; ============================================================================

(defn parse-session-id
  "Parse session ID to determine type and components.
   Returns {:type :local|:github, ...} with type-specific keys.
   Throws on malformed session IDs (e.g., github: prefix with invalid PR number)."
  [session-id]
  (cond
    (str/starts-with? session-id "github:")
    (let [rest (subs session-id 7)  ; After "github:"
          [owner-repo pr-str] (str/split rest #":" 2)
          [owner repo] (str/split owner-repo #"/" 2)
          pr-num (js/parseInt pr-str 10)]
      (if (js/isNaN pr-num)
        (throw (ex-info "Invalid GitHub session ID: PR number must be numeric"
                        {:session-id session-id :pr-str pr-str}))
        {:type :github
         :owner owner
         :repo repo
         :pr-number pr-num}))

    (str/starts-with? session-id "local:")
    {:type :local
     :hash (subs session-id 6)}

    ;; Backwards compatibility: no prefix = local
    :else
    {:type :local
     :hash session-id}))

(defn session-type
  "Get the type of a session from its ID."
  [session-id]
  (:type (parse-session-id session-id)))

(def ^:private github-pr-patterns
  "Regex patterns for GitHub PR URLs."
  [;; https://github.com/owner/repo/pull/123
   #"https?://github\.com/([^/]+)/([^/]+)/pull/(\d+)"
   ;; github.com/owner/repo/pull/123 (without protocol)
   #"github\.com/([^/]+)/([^/]+)/pull/(\d+)"
   ;; owner/repo#123
   #"^([^/]+)/([^/#]+)#(\d+)$"])

(defn parse-github-pr-url
  "Parse a GitHub PR URL or shorthand into components.
   Returns {:owner :repo :pr-number} or nil if not a valid PR reference."
  [url-or-ref]
  (when (and url-or-ref (string? url-or-ref))
    (some (fn [pattern]
            (when-let [match (re-matches pattern (str/trim url-or-ref))]
              {:owner (nth match 1)
               :repo (nth match 2)
               :pr-number (js/parseInt (nth match 3) 10)}))
          github-pr-patterns)))

(defn github-session-id
  "Generate session ID for a GitHub PR."
  [owner repo pr-number]
  (str "github:" owner "/" repo ":" pr-number))

(defn local-session-id
  "Generate session ID for a local repository."
  [project branch]
  (str "local:" (util/session-id project branch)))

(defn- session-key-branch
  "Branch part of a local session key. Every detached checkout reports
   \"HEAD\", so those are keyed by their path (util/detached-key-branch).
   The path is canonical
   (symlinks followed), so one checkout reached by two paths keeps one
   session; moving or renaming the checkout starts a new session."
  [branch repo-path]
  (if (= branch "HEAD")
    (util/detached-key-branch (fs/realpathSync repo-path))
    branch))

;; ============================================================================
;; Backend Factory
;; ============================================================================

(defn create-backend
  "Create appropriate backend for a session.
   Returns Promise of {:backend <ReviewBackend>} or {:error <message>} or {:requires-auth/:requires-pat}.
   For local sessions, returns immediately. For GitHub, tries tokens with fallback."
  [session]
  (let [session-id (:id session)]
    (case (session-type session-id)
      :local
      (let [repo-path (:repo-path session)
            target-branch (:target-branch session)]
        (js/Promise.resolve
         {:backend (local/create-local-backend repo-path target-branch session-id (:branch session))}))

      :github
      (let [{:keys [owner repo pr-number]} (parse-session-id session-id)
            tokens (github-oauth/get-all-tokens owner repo)]
        (if (empty? tokens)
          (let [base (config/base-url)]
            (js/Promise.resolve
             {:requires-auth true
              :message "GitHub authentication required."
              :auth-url (str base "/oauth/github?return_to=/session/" session-id)}))
          ;; Try tokens with fallback - the returned backend already has
          ;; the working token stored and will use it for all operations
          (-> (try-tokens-sequentially owner repo pr-number tokens)
              (.then (fn [result]
                       (if (:success result)
                         ;; Return the backend that was created with the working token
                         {:backend (:backend result)}
                         (if (:oauth-restricted result)
                           (let [base (config/base-url)]
                             {:requires-pat true
                              :message "OAuth token cannot access this repo. Add a PAT."
                              :settings-url (str base "/#github")})
                           {:error (str "Failed to access repo: " (:last-error result))})))))))

      (js/Promise.resolve
       {:error (str "Unknown session type for ID: " session-id)}))))

;; ============================================================================
;; Pure Functions - operate on data, no side effects
;; ============================================================================

(defn compute-file-set
  "Compute the set of files in review for a session.
   Pure function: (session, git-changed-files, untracked-files) -> sorted file list

   Registered files and manual additions are only included if they:
   - Have changes (in git-changed-files), OR
   - Are untracked files"
  [session git-changed-files untracked-files]
  (let [{:keys [registered-files manual-additions manual-removals]} session
        git-files (set (map :path git-changed-files))
        untracked (set untracked-files)
        ;; Only keep registered files that still have changes or are untracked
        relevant-registered (filter #(or (git-files %) (untracked %))
                                    (keys registered-files))
        ;; Only keep manual additions that still have changes or are untracked
        relevant-additions (filter #(or (git-files %) (untracked %))
                                   manual-additions)
        all-files (set/union git-files (set relevant-registered) (set relevant-additions))]
    (-> all-files
        (set/difference (set manual-removals))
        sort
        vec)))

(defn compute-registrations
  "Compute new registration map after adding paths.
   Pure function: (current-registrations, paths, agent-id) -> new-registrations"
  [current paths agent-id]
  (reduce (fn [acc path]
            (if (contains? acc path)
              acc  ; Don't overwrite existing
              (assoc acc path agent-id)))
          current
          paths))

(defn compute-unregistrations
  "Compute new registration map after removing paths.
   Only removes paths registered by the given agent.
   Pure function: (current-registrations, paths, agent-id) -> new-registrations"
  [current paths agent-id]
  (let [removable (filter #(= agent-id (get current %)) paths)]
    (apply dissoc current removable)))

(defn compute-file-addition
  "Compute new session state after manually adding a file.
   Pure function: session -> updated-session"
  [session path]
  (update session :manual-additions
          (fn [additions] (vec (conj (set additions) path)))))

(defn compute-file-removal
  "Compute new session state after removing a file.
   Returns [updated-session action] where action is :removed-from-additions or :added-to-removals"
  [session path]
  (let [additions (set (:manual-additions session))]
    (if (contains? additions path)
      ;; Was manually added - remove from additions
      [(update session :manual-additions
               (fn [a] (vec (disj (set a) path))))
       :removed-from-additions]
      ;; Tracked file - add to removals
      [(update session :manual-removals
               (fn [r] (vec (conj (set r) path))))
       :added-to-removals])))

(defn compute-file-restoration
  "Compute new session state after restoring an excluded file.
   Pure function: session -> updated-session"
  [session path]
  (update session :manual-removals
          (fn [removals] (vec (disj (set removals) path)))))

;; ============================================================================
;; Validation
;; ============================================================================

(defn validate-repo-path
  "Validate that repo-path exists and is a directory.
   Returns {:valid true :path <resolved-path>} or {:valid false :error <message>}"
  [repo-path]
  (if (nil? repo-path)
    {:valid false :error "repo_path is required"}
    (let [resolved (path/resolve repo-path)]
      (cond
        (not (fs/existsSync resolved))
        {:valid false :error (str "Path does not exist: " resolved)}

        (not (.isDirectory (fs/statSync resolved)))
        {:valid false :error (str "Path is not a directory: " resolved)}

        :else
        {:valid true :path resolved}))))

;; ============================================================================
;; Impure Functions - interact with database
;; ============================================================================

(defn- get-or-create-local-session
  "Get or create a local repository session.
   Always returns a Promise for consistency with GitHub sessions."
  [{:keys [repo-path project branch target-branch]}]
  (js/Promise.resolve
   (let [validation (validate-repo-path repo-path)]
     (cond
       (not (:valid validation))
       {:error (:error validation)}

       (some util/option-like-ref? [branch target-branch])
       {:error "Invalid branch name: must not start with '-'"}

       :else
       (let [resolved-path (:path validation)
             project (or project (git/get-project-id resolved-path))
             branch (or branch (git/get-current-branch resolved-path))
             target-branch (or target-branch (git/detect-default-branch resolved-path))
             session-id (local-session-id project (session-key-branch branch resolved-path))]
         (if-let [existing (db/get-session session-id)]
           {:session existing :is-new false}
           {:session (db/create-session!
                      {:id session-id
                       :session-type "local"
                       :project project
                       :branch branch
                       :target-branch target-branch
                       :repo-path resolved-path})
            :is-new true}))))))

(defn- oauth-restriction-error?
  "Check if error message indicates OAuth app access restrictions.
   Only matches specific OAuth restriction messages - not generic 'not found' errors
   which could indicate a typo in the repo URL or genuinely deleted repo."
  [error-msg]
  (and (string? error-msg)
       (or (str/includes? error-msg "OAuth App access restrictions")
           (str/includes? error-msg "Resource not accessible by integration"))))

(defn- try-token-for-pr
  "Try to fetch PR context with a single token.
   Returns promise of:
   - On success: {:success true :backend <GitHubBackend> :context <map>}
     The backend has the working token stored and will use it for all operations.
   - On failure: {:success false :error <string> :oauth-restricted <bool>}"
  [owner repo pr-number token-record]
  (let [backend (github/create-github-backend
                 owner repo pr-number (:access-token token-record))]
    (-> (proto/get-context backend)
        (.then (fn [context]
                 {:success true :backend backend :context context}))
        (.catch (fn [err]
                  (let [msg (or (.-message err) (str err))]
                    {:success false
                     :error msg
                     :oauth-restricted (oauth-restriction-error? msg)}))))))

(defn- try-tokens-sequentially
  "Try tokens one by one until success. Returns promise.
   Returns {:success ... :context ...} or {:all-failed true :last-error ... :oauth-restricted bool}.
   Always tries remaining tokens on failure (token might be revoked, rate limited, etc.).

   Note: While reduce iterates through all tokens, the Promise chain achieves
   early exit via short-circuit: once :success is true, subsequent iterations
   just pass through the successful result without attempting more tokens."
  [owner repo pr-number tokens]
  (reduce
   (fn [prev-promise token]
     (-> prev-promise
         (.then (fn [prev-result]
                  (if (:success prev-result)
                    ;; Previous succeeded - pass through
                    prev-result
                    ;; Previous failed - try this token
                    (-> (try-token-for-pr owner repo pr-number token)
                        (.then (fn [result]
                                 (if (:success result)
                                   result
                                   ;; Propagate oauth-restricted flag from any failure
                                   (update result :oauth-restricted
                                           #(or % (:oauth-restricted prev-result))))))))))))
   (js/Promise.resolve {:all-failed true :last-error "No tokens available"})
   tokens))

(def ^:private github-slug-re
  "Strict GitHub owner/repo pattern. Owners and repos are GitHub handles:
   alphanumerics, `-`, `_`, and `.` — no colons, slashes, spaces, or
   other punctuation. Anchored at both ends so we can't accept
   `github:session:foo/bar` or `github:owner/repo/extra` downstream."
  #"^[A-Za-z0-9._-]+/[A-Za-z0-9._-]+$")

(defn parse-project
  "Parse an 'owner/repo' string into {:owner ... :repo ...}.
   Returns nil if the input does not match the strict GitHub slug
   pattern `[A-Za-z0-9._-]+/[A-Za-z0-9._-]+`. This means: exactly one
   slash, non-empty parts, and no reserved punctuation (in particular,
   no `:` so `session:foo/bar` and similar are rejected)."
  [s]
  (when (and (string? s) (re-matches github-slug-re s))
    (let [[owner repo] (str/split s #"/" 2)]
      {:owner owner :repo repo})))

(defn- get-or-create-github-session
  "Get or create a GitHub PR session.
   Always returns a Promise for consistency with local sessions.
   Tries OAuth token first, falls back to PATs on org restriction errors."
  [{:keys [owner repo pr-number]}]
  (let [session-id (github-session-id owner repo pr-number)
        tokens (github-oauth/get-all-tokens owner repo)]
    ;; Check if session exists
    (if-let [existing (db/get-session session-id)]
      (js/Promise.resolve {:session existing :is-new false})
      ;; Need to create - check for tokens
      (if (empty? tokens)
        ;; No tokens - require auth
        (let [base (config/base-url)]
          (js/Promise.resolve
           {:requires-auth true
            :message "GitHub authentication required. Click the auth_url to connect your GitHub account, then retry this request."
            :auth-url (str base "/oauth/github?return_to=/session/" session-id)}))
        ;; Try tokens with fallback
        (-> (try-tokens-sequentially owner repo pr-number tokens)
            (.then (fn [result]
                     (if (:success result)
                       ;; Success - create session
                       (let [context (:context result)]
                         {:session (db/create-session!
                                    {:id session-id
                                     :session-type "github"
                                     :project (str owner "/" repo)
                                     :branch (:head-branch context)
                                     :target-branch (:base-branch context)
                                     :repo-path (str "https://github.com/" owner "/" repo)
                                     :github-owner owner
                                     :github-repo repo
                                     :github-pr-number pr-number})
                          :is-new true})
                       ;; All tokens failed
                       (if (:oauth-restricted result)
                         ;; OAuth restriction - suggest PAT
                         (let [base (config/base-url)]
                           {:requires-pat true
                            :message (str "This repository restricts OAuth app access (common for forks from organizations with security policies). "
                                          "Create a Personal Access Token at github_pat_url, then add it at settings_url and retry.")
                            :settings-url (str base "/#github")
                            :github-pat-url "https://github.com/settings/tokens/new?scopes=repo&description=differ-access"})
                         ;; Other error
                         {:error (str "Failed to fetch PR: " (:last-error result))})))))))))

(defn get-or-create-session
  "Get existing session or create new one.
   Accepts either:
   - {:repo-path ...} for local repositories
   - {:github-pr ...} with PR URL like 'https://github.com/owner/repo/pull/123'
   - {:owner :repo :pr-number} for GitHub PRs directly

   Returns {:session ... :is-new bool} or {:error ...} or {:requires-auth :auth-url}."
  [{:keys [repo-path github-pr owner repo pr-number] :as params}]
  (cond
    ;; GitHub PR by URL
    github-pr
    (if-let [parsed (parse-github-pr-url github-pr)]
      (get-or-create-github-session parsed)
      {:error (str "Invalid GitHub PR URL: " github-pr)})

    ;; GitHub PR by components
    (and owner repo pr-number)
    (get-or-create-github-session {:owner owner :repo repo :pr-number pr-number})

    ;; Local repository
    repo-path
    (get-or-create-local-session params)

    :else
    {:error "Must provide either repo-path for local or github-pr/owner+repo+pr-number for GitHub"}))

(defn- with-unresolved-count
  "Add unresolved comment count to session."
  [session]
  (when session
    (assoc session :unresolved-count
           (db/count-unresolved-comments (:id session)))))

(defn list-sessions
  "List all sessions with unresolved counts."
  ([] (list-sessions nil))
  ([project]
   (mapv with-unresolved-count (db/list-sessions project))))

(defn annotate-prs-with-sessions
  "Join GitHub PRs with differ sessions. For each PR, if a session exists
   with matching github-pr-number, add :has-session, :session-id, and
   :unresolved-count. Otherwise set :has-session to false."
  [prs sessions]
  (let [session-by-pr (->> sessions
                           (filter :github-pr-number)
                           (map (juxt :github-pr-number identity))
                           (into {}))]
    (mapv (fn [pr]
            (if-let [s (get session-by-pr (:number pr))]
              (assoc pr
                     :has-session      true
                     :session-id       (:id s)
                     :unresolved-count (:unresolved-count s))
              (assoc pr :has-session false)))
          prs)))

(defn- try-tokens-with
  "Generic token fallback helper. `action` is a 1-arg function that takes a
   token record and returns a Promise resolving to either
     {:success true ...}
   or
     {:success false :error ... :oauth-restricted bool}.
   Iterates through tokens, returning the first success. If all fail,
   returns {:all-failed true :last-error ... :oauth-restricted bool}."
  [tokens action]
  (reduce
   (fn [prev-promise token]
     (-> prev-promise
         (.then (fn [prev-result]
                  (if (:success prev-result)
                    prev-result
                    (-> (action token)
                        (.then (fn [result]
                                 (if (:success result)
                                   result
                                   (update result :oauth-restricted
                                           #(or % (:oauth-restricted prev-result))))))))))))
   (js/Promise.resolve {:all-failed true :last-error "No tokens available"})
   tokens))

(defn list-github-prs
  "Fetch GitHub PRs for a repo and annotate them with local session state.
   opts: {:owner :repo :state :limit}
   Returns a Promise of one of:
     {:prs [...] :truncated bool}
     {:requires-auth true :auth-url ... :message ...}
     {:requires-pat true :settings-url ... :github-pat-url ... :message ...}
     {:error ...}"
  [{:keys [owner repo state limit]}]
  (let [tokens (github-oauth/get-all-tokens owner repo)]
    (if (empty? tokens)
      (let [base (config/base-url)]
        (js/Promise.resolve
         {:requires-auth true
          :message "GitHub authentication required. Click the auth_url to connect your GitHub account, then retry this request."
          :auth-url (str base "/oauth/github")}))
      (let [action (fn [token-record]
                     (-> (gh-api/list-pull-requests
                          (:access-token token-record)
                          owner repo
                          {:state state :limit limit})
                         (.then (fn [result]
                                  (assoc result :success true)))
                         (.catch (fn [err]
                                   (let [msg (or (.-message err) (str err))]
                                     {:success false
                                      :error msg
                                      :oauth-restricted (oauth-restriction-error? msg)})))))]
        (-> (try-tokens-with tokens action)
            (.then (fn [result]
                     (cond
                       (:success result)
                       (let [all-sessions (list-sessions (str owner "/" repo))
                             annotated (annotate-prs-with-sessions (:prs result) all-sessions)]
                         {:prs annotated :truncated (:truncated result)})

                       (:oauth-restricted result)
                       (let [base (config/base-url)]
                         {:requires-pat true
                          :message (str "This repository restricts OAuth app access (common for forks from organizations with security policies). "
                                        "Create a Personal Access Token at github_pat_url, then add it at settings_url and retry.")
                          :settings-url (str base "/#github")
                          :github-pat-url "https://github.com/settings/tokens/new?scopes=repo&description=differ-access"})

                       :else
                       {:error (str "Failed to fetch PRs: "
                                    (or (:error result) (:last-error result)))}))))))))

(defn get-session
  "Get session by ID with unresolved count."
  [session-id]
  (with-unresolved-count (db/get-session session-id)))

(defn register-files!
  "Register files with a session. Returns newly registered paths."
  [session-id paths agent-id]
  (when-let [session (db/get-session session-id)]
    (let [current (:registered-files session)
          updated (compute-registrations current paths agent-id)
          newly-added (remove #(contains? current %) paths)]
      (db/update-session! session-id {:registered-files updated})
      (vec newly-added))))

(defn unregister-files!
  "Unregister files from a session. Returns unregistered paths."
  [session-id paths agent-id]
  (when-let [session (db/get-session session-id)]
    (let [current (:registered-files session)
          updated (compute-unregistrations current paths agent-id)
          removed (filter #(= agent-id (get current %)) paths)]
      (db/update-session! session-id {:registered-files updated})
      (vec removed))))

(defn add-manual-file!
  "Manually add a file to the review set."
  [session-id path]
  (when-let [session (db/get-session session-id)]
    (let [updated (compute-file-addition session path)]
      (db/update-session! session-id
                          {:manual-additions (:manual-additions updated)})
      path)))

(defn remove-manual-file!
  "Remove a file from the review set.
   Returns {:action :removed-from-additions|:added-to-removals :path path}"
  [session-id path]
  (when-let [session (db/get-session session-id)]
    (let [[updated action] (compute-file-removal session path)]
      (db/update-session! session-id
                          (select-keys updated [:manual-additions :manual-removals]))
      {:action action :path path})))

(defn restore-file!
  "Restore an excluded file back to the review set."
  [session-id path]
  (when-let [session (db/get-session session-id)]
    (let [updated (compute-file-restoration session path)]
      (db/update-session! session-id
                          {:manual-removals (:manual-removals updated)})
      path)))

(defn get-review-state
  "Get full review state for a session including files and comments."
  [session-id repo-path]
  (when-let [session (get-session session-id)]
    (let [source-branch (not-empty (:branch session))
          git-files (git/get-changed-files repo-path (:target-branch session) source-branch)
          untracked (git/get-untracked-files repo-path)
          files (compute-file-set session git-files untracked)
          comments (db/list-comments session-id)]
      {:session-id session-id
       :project (:project session)
       :branch (:branch session)
       :target-branch (:target-branch session)
       :repo-path (:repo-path session)
       :files files
       :excluded-files (:manual-removals session)
       :comments comments
       :unresolved-count (schema/count-unresolved-threads comments)})))

(defn archive-session!
  "Archive/delete a session and all its data."
  [session-id]
  (db/delete-session! session-id))

(defn request-review!
  "Request external review for a session.
   Creates backend, calls request-review!, and ensures session exists for new PRs.
   Returns Promise of review result or error."
  [session opts]
  (-> (create-backend session)
      (.then (fn [result]
               (if (:error result)
                 (throw (js/Error. (:error result)))
                 (proto/request-review! (:backend result) opts))))
      (.then (fn [review-result]
               ;; When a new PR was created, ensure session exists in DB
               (if (= :created (:status review-result))
                 (let [new-session-id (:review-session-id review-result)
                       parsed (parse-session-id new-session-id)]
                   (-> (get-or-create-session
                        {:owner (:owner parsed)
                         :repo (:repo parsed)
                         :pr-number (:pr-number parsed)})
                       (.then (fn [session-result]
                                (if (:error session-result)
                                  ;; Log but don't fail - PR was created successfully
                                  (do (js/console.warn "Failed to create session for new PR:"
                                                       (:error session-result))
                                      review-result)
                                  review-result)))))
                 review-result)))))
