(ns differ.pull-request
  "GitHub Pull Request creation operations.

   Provides functionality to:
   1. Push a local branch to GitHub
   2. Create a PR (or return existing one)
   3. Validate permissions via whitelist"
  (:require [differ.push-permissions :as perms]
            [differ.github-oauth :as github-oauth]
            [differ.github-api :as gh-api]
            [differ.config :as config]
            [differ.git-exec :refer [exec-git]]
            [clojure.string :as str]
            ["child_process" :as cp]
            ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]))

(defn normalize-pr-state
  "Normalize PR state to lowercase string, defaulting to 'open'.
   Examples: 'OPEN' -> 'open', 'Merged' -> 'merged', nil -> 'open', '' -> 'open'"
  [state]
  (str/lower-case (if (seq state) state "open")))

(defn pr-terminal-state?
  "Check if PR state indicates the PR is closed or merged."
  [state]
  (contains? #{"closed" "merged"} (normalize-pr-state state)))

(defn- git-repo?
  "Check if directory is a git repository."
  [dir]
  (some? (exec-git dir "rev-parse" "--git-dir")))

(defn- get-remote-url
  "Get the remote origin URL, or nil if not set."
  [repo-path]
  (exec-git repo-path "remote" "get-url" "origin"))

(defn- get-current-branch
  "Get the current branch name, or 'working' if not in a git repo."
  [repo-path]
  (or (exec-git repo-path "rev-parse" "--abbrev-ref" "HEAD")
      "working"))

(defn- detect-default-branch
  "Detect the default branch (main or master)."
  [repo-path]
  (let [remote-head (exec-git repo-path "symbolic-ref" "refs/remotes/origin/HEAD" "--short")
        remote-branch (when remote-head
                        (last (str/split remote-head #"/")))]
    (or remote-branch
        (when (exec-git repo-path "rev-parse" "--verify" "main") "main")
        (when (exec-git repo-path "rev-parse" "--verify" "master") "master")
        "main")))

;; Git command execution (async version)

(defn- exec-git-async
  "Execute git command asynchronously, returning a Promise.
   Resolves to {:success true :stdout string} or {:success false :error string}.
   Uses spawn with args array to avoid shell injection vulnerabilities.
   `env` is added to the process environment."
  [repo-path args & [env]]
  (js/Promise.
   (fn [resolve _reject]
     (let [proc (cp/spawn "git" (clj->js args)
                          #js {:cwd repo-path :encoding "utf8"
                               :env (js/Object.assign #js {} js/process.env (clj->js env))})
           stdout-chunks #js []
           stderr-chunks #js []]
       (.on (.-stdout proc) "data" #(.push stdout-chunks %))
       (.on (.-stderr proc) "data" #(.push stderr-chunks %))
       (.on proc "close"
            (fn [code]
              (let [stdout-str (str/trim (.join stdout-chunks ""))
                    stderr-str (.join stderr-chunks "")]
                (if (zero? code)
                  (resolve {:success true
                            :stdout stdout-str})
                  (resolve {:success false
                            :error (if (seq stderr-str) stderr-str (str "Exit code: " code))
                            :exit-code code})))))
       (.on proc "error"
            (fn [err]
              (resolve {:success false
                        :error (.-message err)
                        :exit-code nil})))))))

;; Use shared GraphQL request from github-api
(def ^:private graphql-request gh-api/graphql-request)

;; GraphQL queries/mutations

(def find-pr-query
  "query($owner: String!, $repo: String!, $head: String!) {
    repository(owner: $owner, name: $repo) {
      pullRequests(headRefName: $head, states: [OPEN], first: 1) {
        nodes {
          number
          url
          title
          state
          baseRefName
          headRefName
        }
      }
    }
  }")

(def get-repo-id-query
  "query($owner: String!, $repo: String!) {
    repository(owner: $owner, name: $repo) {
      id
    }
  }")

(def create-pr-mutation
  "mutation($input: CreatePullRequestInput!) {
    createPullRequest(input: $input) {
      pullRequest {
        number
        url
        title
        state
        baseRefName
        headRefName
      }
    }
  }")

;; Subscription

(defn- subscribe-to-pr!
  "Subscribe to a PR to receive notifications for all activity.
   Uses GitHub's subscription API to explicitly subscribe the token owner.
   Returns Promise that resolves on success or logs warning on failure."
  [token owner repo pr-number]
  (let [url (str "https://api.github.com/repos/" owner "/" repo "/issues/" pr-number "/subscription")]
    (-> (gh-api/rest-request token url {:method "PUT"
                                        :body {:subscribed true
                                               :ignored false}})
        (.then (fn [_] true))
        (.catch (fn [err]
                  ;; Log but don't fail - subscription is nice-to-have
                  (js/console.warn "Failed to subscribe to PR:" (ex-message err))
                  false)))))

;; Core functions

(defn- get-last-commit-message
  "Get the last commit message for default PR title.
   Returns a Promise of the commit message or nil."
  [repo-path]
  (-> (exec-git-async repo-path ["log" "-1" "--format=%s"])
      (.then (fn [result]
               (when (:success result)
                 (:stdout result))))
      (.catch (fn [_] nil))))

(defn- token-git-env
  "Git config (as env vars, not argv, so other users can't see it) that
   authenticates to github.com with `token`. Credential helpers are cleared
   so a rejected token can't fall back to stored credentials."
  [token]
  {"GIT_CONFIG_COUNT" "2"
   "GIT_CONFIG_KEY_0" "http.https://github.com/.extraheader"
   "GIT_CONFIG_VALUE_0" (str "Authorization: Basic "
                             (.toString (js/Buffer.from (str "x-access-token:" token)) "base64"))
   "GIT_CONFIG_KEY_1" "credential.helper"
   "GIT_CONFIG_VALUE_1" ""
   "GIT_TERMINAL_PROMPT" "0"})

(defn push-with-token!
  "Push repo-path's `branch` to `url` as `token`. The caller owns repo-path, so
   the authenticated push runs in a scratch repo that only borrows its objects:
   none of the caller's hooks or config run while the token is in reach.
   Returns Promise of {:success true} or {:success false :error string}."
  [repo-path branch url token]
  (let [scratch (fs/mkdtempSync (path/join (os/tmpdir) "differ-push-"))]
    (-> (exec-git-async repo-path ["rev-parse" "--path-format=absolute" "--git-common-dir"
                                   (str "refs/heads/" branch)])
        (.then (fn [{:keys [success stdout] :as resolved}]
                 (if-not success
                   resolved
                   (let [[git-dir sha] (str/split-lines stdout)]
                     (-> (exec-git-async scratch ["init" "-q" "--bare"])
                         (.then (fn [_]
                                  (fs/writeFileSync (path/join scratch "objects" "info" "alternates")
                                                    (path/join git-dir "objects"))
                                  (when (fs/existsSync (path/join git-dir "shallow"))
                                    (fs/copyFileSync (path/join git-dir "shallow") (path/join scratch "shallow")))
                                  (exec-git-async scratch ["push" url (str sha ":refs/heads/" branch)]
                                                  (token-git-env token)))))))))
        (.finally #(fs/rmSync scratch #js {:recursive true :force true})))))

(defn push-branch!
  "Push `branch` without forcing: creates the remote branch or fast-forwards it,
   and fails if it has diverged.
   With a :github-identities token for owner/repo, pushes to that repo's GitHub
   URL as that token. Otherwise runs 'git push -u origin <branch>' with git's
   own credentials.
   Returns Promise of {:success true} or {:success false :error string}."
  [repo-path branch owner repo]
  (if-let [identity (github-oauth/configured-identity owner repo)]
    (push-with-token! repo-path branch (str "https://github.com/" owner "/" repo ".git") (:token identity))
    (exec-git-async repo-path ["push" "-u" "origin" branch])))

(defn- get-existing-pr
  "Check if a PR already exists for this branch.
   Returns Promise of PR data or nil."
  [token owner repo branch]
  (-> (graphql-request token find-pr-query
                       {:owner owner :repo repo :head branch})
      (.then (fn [data]
               (first (get-in data [:repository :pullRequests :nodes]))))))

(defn- get-repository-id
  "Get the GitHub node ID for a repository."
  [token owner repo]
  (-> (graphql-request token get-repo-id-query {:owner owner :repo repo})
      (.then (fn [data]
               (get-in data [:repository :id])))))

(defn- create-pr!
  "Create a new PR via GitHub GraphQL API.
   Returns Promise of PR data."
  [token owner repo {:keys [title body base head draft]}]
  (-> (get-repository-id token owner repo)
      (.then (fn [repo-id]
               (when-not repo-id
                 (throw (ex-info (str "Repository not found: " owner "/" repo)
                                 {:code :repo-not-found})))
               (graphql-request token create-pr-mutation
                                {:input {:repositoryId repo-id
                                         :title title
                                         :body (or body "")
                                         :baseRefName base
                                         :headRefName head
                                         :draft (boolean draft)}})))))

(defn- try-tokens-for-pr
  "Try tokens sequentially until one works for PR creation.
   Returns Promise of {:token ... :owner ... :repo ...} or {:error ... :details [...]}."
  ([owner repo tokens]
   (try-tokens-for-pr owner repo tokens []))
  ([owner repo tokens errors]
   (if (empty? tokens)
     (js/Promise.resolve
      {:error (if (seq errors)
                (str "Could not access repository with any token. Errors: "
                     (str/join "; " errors))
                "No tokens available")
       :details errors})
     (let [[token-record & remaining] tokens
           token-name (or (:name token-record) "token")]
       (-> (get-repository-id (:access-token token-record) owner repo)
           (.then (fn [repo-id]
                    (if repo-id
                      {:token (:access-token token-record)
                       :owner owner
                       :repo repo}
                      (try-tokens-for-pr owner repo remaining
                                         (conj errors (str token-name ": repository not found"))))))
           (.catch (fn [err]
                     (try-tokens-for-pr owner repo remaining
                                        (conj errors (str token-name ": " (ex-message err)))))))))))

(defn- push-and-create-pr!
  "Push branch and create/find PR. Returns Promise of PR result map.
   This is the async core of create-pull-request!, extracted for clarity.

   Args:
     token - GitHub access token
     opts - Map with :repo-path, :owner, :repo-name, :branch, :base, :title, :body, :draft

   Returns Promise resolving to:
     {:pr-url ... :pr-number ... :created true/false ...} on success
     Rejects with ex-info on failure."
  [token {:keys [repo-path owner repo-name branch base title body draft]}]
  (-> (push-branch! repo-path branch owner repo-name)
      (.then (fn [push-result]
               (when-not (:success push-result)
                 (throw (ex-info (str "Push failed: " (:error push-result))
                                 {:code :push-failed
                                  :details (:error push-result)})))
               (get-existing-pr token owner repo-name branch)))
      (.then (fn [existing-pr]
               (if existing-pr
                 ;; Return existing PR
                 {:pr-url (:url existing-pr)
                  :pr-number (:number existing-pr)
                  :pr-state (normalize-pr-state (:state existing-pr))
                  :created false
                  :branch branch
                  :base-branch (:baseRefName existing-pr)
                  :title (:title existing-pr)}
                 ;; Create new PR
                 (-> (if title
                       (js/Promise.resolve title)
                       (get-last-commit-message repo-path))
                     (.then (fn [commit-msg]
                              (create-pr! token owner repo-name
                                          {:title (or commit-msg branch)
                                           :body body
                                           :base base
                                           :head branch
                                           :draft draft})))
                     (.then (fn [result]
                              (let [pr (get-in result [:createPullRequest :pullRequest])
                                    pr-data {:pr-url (:url pr)
                                             :pr-number (:number pr)
                                             :pr-state (normalize-pr-state (:state pr))
                                             :created true
                                             :branch (:headRefName pr)
                                             :base-branch (:baseRefName pr)
                                             :title (:title pr)}]
                                ;; Subscribe to PR for notifications, then return result
                                (-> (subscribe-to-pr! token owner repo-name (:number pr))
                                    (.then (fn [_] pr-data))))))))))))

(defn create-pull-request!
  "Main entry point: validate permissions, push, and create PR.

   Args:
     params - Map with:
       :repo-path - Absolute path to local git repo (required)
       :title - PR title (optional, defaults to last commit message)
       :body - PR description (optional)
       :base-branch - Base branch to merge into (optional, auto-detected)
       :draft - Create as draft PR (optional, default false)

   Returns Promise that always resolves (never rejects) with one of:
     {:pr-url ... :pr-number ... :created true/false ...} on success
     {:error ... :code ...} on failure

   Note: This 'never-rejects' pattern simplifies caller error handling but
   requires callers to check for :error in the result rather than using .catch."
  [{:keys [repo-path title body base-branch draft]}]
  (js/Promise.
   (fn [resolve _reject]
     (try
       ;; Step 1: Validate repo path is absolute (security: prevent path traversal)
       (when-not (and (string? repo-path) (path/isAbsolute repo-path))
         (throw (ex-info "repo-path must be an absolute path"
                         {:code :invalid-path :repo-path repo-path})))

       ;; Step 2: Validate it's a git repository
       (when-not (git-repo? repo-path)
         (throw (ex-info "Not a git repository"
                         {:code :not-git-repo :repo-path repo-path})))

       ;; Step 3: Get branch and remote info
       (let [branch (get-current-branch repo-path)
             remote-url (get-remote-url repo-path)
             base (or base-branch (detect-default-branch repo-path))]

         ;; Step 4: Check for detached HEAD state
         (when (= branch "HEAD")
           (throw (ex-info "Cannot create PR from detached HEAD state - please checkout a branch first"
                           {:code :detached-head :repo-path repo-path})))

         (when-not remote-url
           (throw (ex-info "No remote 'origin' configured"
                           {:code :no-remote :repo-path repo-path})))

         ;; Step 5: Validate permissions
         (let [{:keys [repo]} (perms/validate-push! repo-path remote-url branch)
               [owner repo-name] (str/split repo #"/" 2)
               tokens (github-oauth/get-all-tokens owner repo-name)]

           ;; Step 6: Check for tokens
           (when (empty? tokens)
             (throw (ex-info "GitHub authentication required"
                             {:code :no-auth
                              :auth-url (str (config/base-url) "/oauth/github")})))

           ;; Step 7: Find working token and execute PR workflow
           (-> (try-tokens-for-pr owner repo-name tokens)
               (.then (fn [token-result]
                        (if (:error token-result)
                          (throw (ex-info (:error token-result)
                                          {:code :token-failed}))
                          (push-and-create-pr! (:token token-result)
                                               {:repo-path repo-path
                                                :owner owner
                                                :repo-name repo-name
                                                :branch branch
                                                :base base
                                                :title title
                                                :body body
                                                :draft draft}))))
               (.then resolve)
               (.catch (fn [err]
                         (resolve {:error (ex-message err)
                                   :code (or (:code (ex-data err)) :unknown)}))))))
       (catch :default e
         (resolve {:error (ex-message e)
                   :code (or (:code (ex-data e)) :unknown)}))))))
