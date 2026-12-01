(ns differ.backend.github-test
  "Tests for the GitHub PR backend implementation.
   Tests pure functions and URL parsing - network calls are not tested here."
  (:require [clojure.test :refer [deftest testing is are async]]
            [clojure.string :as str]
            [differ.backend.github :as github]
            [differ.config :as config]
            [differ.pull-request :as pr]
            [differ.backend.protocol :as proto]))

;; ============================================================================
;; parse-pr-url tests
;; ============================================================================

(deftest parse-pr-url-test
  (testing "parses full GitHub PR URL"
    (is (= {:owner "facebook" :repo "react" :pr-number 12345}
           (github/parse-pr-url "https://github.com/facebook/react/pull/12345"))))

  (testing "parses URL without https://"
    (is (= {:owner "facebook" :repo "react" :pr-number 12345}
           (github/parse-pr-url "github.com/facebook/react/pull/12345"))))

  (testing "parses short format owner/repo#number"
    (is (= {:owner "owner" :repo "repo" :pr-number 123}
           (github/parse-pr-url "owner/repo#123"))))

  (testing "handles various owner/repo formats"
    (is (= {:owner "my-org" :repo "my-repo" :pr-number 1}
           (github/parse-pr-url "my-org/my-repo#1")))
    (is (= {:owner "user123" :repo "project_name" :pr-number 999}
           (github/parse-pr-url "user123/project_name#999"))))

  (testing "returns nil for invalid URLs"
    (is (nil? (github/parse-pr-url "not-a-url")))
    (is (nil? (github/parse-pr-url "https://gitlab.com/owner/repo/pull/123")))
    (is (nil? (github/parse-pr-url "")))))
    ;; Note: passing nil to parse-pr-url throws - function doesn't guard against nil)

;; ============================================================================
;; GraphQL query format tests
;; ============================================================================

(deftest graphql-queries-test
  (testing "pr-query is valid GraphQL"
    (is (string? github/pr-query))
    (is (re-find #"query\(" github/pr-query))
    (is (re-find #"pullRequest" github/pr-query)))

  (testing "pr-files-query uses pagination"
    (is (string? github/pr-files-query))
    (is (re-find #"\$cursor" github/pr-files-query))
    (is (re-find #"pageInfo" github/pr-files-query)))

  (testing "pr-commits-query uses pagination"
    (is (string? github/pr-commits-query))
    (is (re-find #"\$cursor" github/pr-commits-query)))

  (testing "pr-threads-query includes comments"
    (is (string? github/pr-threads-query))
    (is (re-find #"reviewThreads" github/pr-threads-query))
    (is (re-find #"comments" github/pr-threads-query)))

  (testing "file-content-query uses expression"
    (is (string? github/file-content-query))
    (is (re-find #"\$expression" github/file-content-query))
    (is (re-find #"Blob" github/file-content-query)))

  (testing "mutation queries are valid"
    (is (re-find #"mutation\(" github/add-review-thread-mutation))
    (is (re-find #"mutation\(" github/add-issue-comment-mutation))
    (is (re-find #"mutation\(" github/add-thread-reply-mutation))
    (is (re-find #"mutation\(" github/resolve-thread-mutation))
    (is (re-find #"mutation\(" github/unresolve-thread-mutation))
    (is (re-find #"mutation\(" github/submit-review-mutation))))

;; ============================================================================
;; create-github-backend tests
;; ============================================================================

(deftest create-github-backend-test
  (testing "creates backend with correct session ID"
    (let [backend (github/create-github-backend "owner" "repo" 123 "token")]
      (is (some? backend))
      (is (= "github:owner/repo:123" (proto/session-id backend)))))

  (testing "returns :github session type"
    (let [backend (github/create-github-backend "owner" "repo" 123 "token")]
      (is (= :github (proto/session-type backend)))))

  (testing "returns correct session descriptor"
    (let [backend (github/create-github-backend "owner" "repo" 456 "token")
          descriptor (proto/session-descriptor backend)]
      (is (= :github (:type descriptor)))
      (is (= "owner" (:owner descriptor)))
      (is (= "repo" (:repo descriptor)))
      (is (= 456 (:pr-number descriptor))))))

;; ============================================================================
;; Session ID format tests
;; ============================================================================

(deftest session-id-format-test
  (testing "session ID follows github:owner/repo:number format"
    (let [backend (github/create-github-backend "facebook" "react" 12345 "token")
          session-id (proto/session-id backend)]
      (is (= "github:facebook/react:12345" session-id))
      (is (clojure.string/starts-with? session-id "github:"))))

  (testing "session ID handles special characters in owner/repo"
    (let [backend (github/create-github-backend "my-org" "my-project.js" 1 "token")
          session-id (proto/session-id backend)]
      (is (= "github:my-org/my-project.js:1" session-id)))))

;; ============================================================================
;; conversation-items tests
;; ============================================================================

(def ^:private issue-comment
  {:id "IC_1" :body "please rename X" :author {:login "alice"} :createdAt "2026-11-10T00:00:00Z"})

(defn- review [state body]
  {:id (str "R_" state) :state state :body body
   :author {:login "bob"} :submittedAt "2026-11-12T00:00:00Z"})

(deftest conversation-items-normalizes-comments-test
  (is (= [{:id "IC_1" :kind "comment" :text "please rename X"
           :author "alice" :created-at "2026-11-10T00:00:00Z"}]
         (github/conversation-items [issue-comment] [] nil))))

(deftest conversation-items-normalizes-reviews-test
  (is (= [{:id "R_CHANGES_REQUESTED" :kind "review" :state "CHANGES_REQUESTED"
           :text "fix the tests" :author "bob" :created-at "2026-11-12T00:00:00Z"}]
         (github/conversation-items [] [(review "CHANGES_REQUESTED" "fix the tests")] nil))))

;; An empty COMMENTED review is just the wrapper GitHub creates around inline
;; thread comments, which get-comments already returns.
(deftest conversation-items-review-filtering-test
  (are [state body kept?]
       (= kept? (boolean (seq (github/conversation-items [] [(review state body)] nil))))
    "COMMENTED"         ""       false
    "COMMENTED"         "nice"   true
    "APPROVED"          ""       true
    "CHANGES_REQUESTED" ""       true
    "DISMISSED"         "old"    true
    "PENDING"           "draft"  false))

(deftest conversation-items-since-filter-test
  (are [since ids]
       (= ids (mapv :id (github/conversation-items
                         [issue-comment] [(review "APPROVED" "lgtm")] since)))
    nil                    ["IC_1" "R_APPROVED"]
    "2026-11-11T00:00:00Z" ["R_APPROVED"]
    "2026-11-12T00:00:00Z" []))

;; ============================================================================
;; submit-review! APPROVE tests (fetch stubbed)
;; ============================================================================

(def ^:private head-sha "0123456789abcdef0123456789abcdef01234567")

(defn- fake-github
  "A fetch stub answering the GraphQL calls submit-review! makes, recording
   each {:query :variables} in `calls`. Like GitHub, it rejects a review
   event outside the enum, null included."
  [calls pending-review-id]
  (fn [_url opts]
    (let [{:strs [query variables]} (js->clj (js/JSON.parse (.-body opts)))
          event (get-in variables ["input" "event"])
          review-mutation? (some #(str/includes? query %) ["submitPullRequestReview(" "addPullRequestReview("])
          data (cond
                 (str/includes? query "submitPullRequestReview(")
                 {:submitPullRequestReview {:pullRequestReview {:id pending-review-id :state "APPROVED"}}}

                 (str/includes? query "addPullRequestReview(")
                 {:addPullRequestReview {:pullRequestReview {:id "PRR_new" :state "APPROVED"}}}

                 (str/includes? query "states: [PENDING]")
                 {:repository {:pullRequest {:reviews {:nodes (if pending-review-id
                                                                [{:id pending-review-id :viewerDidAuthor true}]
                                                                [])}}}}

                 :else
                 {:repository {:pullRequest {:id "PR_1" :headRefOid head-sha}}})
          body (if (and review-mutation? (not (#{"COMMENT" "APPROVE" "REQUEST_CHANGES"} event)))
                 {:errors [{:message (str "Expected type PullRequestReviewEvent, got " (pr-str event))}]}
                 {:data data})]
      (swap! calls conj {:query query :variables variables})
      (js/Promise.resolve #js {:ok true :json #(js/Promise.resolve (clj->js body))}))))

(defn- submit!
  "submit-review! on owner/repo#1 with `whitelist` configured, fetch stubbed by
   `fake-fetch`. Resolves to {:result ..} or {:error ..}."
  [whitelist fake-fetch opts]
  (let [original js/globalThis.fetch
        backend (github/create-github-backend "owner" "repo" 1 "token")]
    (set! js/globalThis.fetch fake-fetch)
    (-> (js/Promise.resolve nil)
        (.then (fn [_] (with-redefs [config/get-value #(get {:approve-whitelist whitelist} %)]
                         (proto/submit-review! backend opts))))
        (.then (fn [r] {:result r}) (fn [e] {:error e}))
        (.finally #(set! js/globalThis.fetch original)))))

(def ^:private approve-opts {:body "LGTM" :event "APPROVE" :commit-sha head-sha})

(defn- mutation-input [calls mutation]
  (some #(when (str/includes? (:query %) mutation) (get-in % [:variables "input"])) calls))

(defn- mutations [calls]
  (filter #(str/starts-with? (:query %) "mutation") calls))

(deftest submit-review-approve-denied-for-unlisted-repo-test
  (async done
         (let [calls (atom [])]
           (-> (submit! ["owner/other"] (fake-github calls nil) approve-opts)
               (.then (fn [{:keys [error]}]
                        (is (= :permission-denied (:code (ex-data error))))
                        (is (empty? @calls))))
               (.finally done)))))

(deftest submit-review-approve-requires-full-commit-sha-test
  (async done
         (-> (reduce (fn [p commit-sha]
                       (let [calls (atom [])]
                         (-> p
                             (.then #(submit! ["owner/repo"] (fake-github calls nil)
                                              (assoc approve-opts :commit-sha commit-sha)))
                             (.then (fn [{:keys [error]}]
                                      (is (= :invalid-params (:code (ex-data error))) (pr-str commit-sha))
                                      (is (empty? @calls)))))))
                     (js/Promise.resolve nil)
                     [nil "" "abc123" (str head-sha "0") "z123456789abcdef0123456789abcdef01234567"])
             (.finally done))))

;; commitOID alone doesn't stop an approval counting toward merge once the
;; PR moves on, unless the repo dismisses stale approvals.
(deftest submit-review-approve-refuses-stale-head-test
  (async done
         (let [calls (atom [])]
           (-> (submit! ["owner/repo"] (fake-github calls nil)
                        (assoc approve-opts :commit-sha "fedcba9876543210fedcba9876543210fedcba98"))
               (.then (fn [{:keys [error]}]
                        (is (= :stale-head (:code (ex-data error))))
                        (is (= head-sha (:head (ex-data error))))
                        (is (empty? (mutations @calls)))))
               (.finally done)))))

(deftest submit-review-approve-accepts-uppercase-sha-test
  (async done
         (let [calls (atom [])]
           (-> (submit! ["owner/repo"] (fake-github calls nil)
                        (assoc approve-opts :commit-sha (str/upper-case head-sha)))
               (.then (fn [{:keys [result]}]
                        (is (= "APPROVED" (:state result)))))
               (.finally done)))))

(deftest submit-review-approve-creates-review-pinned-to-commit-test
  (async done
         (let [calls (atom [])]
           (-> (submit! ["owner/*"] (fake-github calls nil) approve-opts)
               (.then (fn [{:keys [result]}]
                        (is (= {:submitted true :review-id "PRR_new" :state "APPROVED"} result))
                        (let [input (mutation-input @calls "addPullRequestReview(")]
                          (is (= ["APPROVE" "PR_1" head-sha]
                                 (map input ["event" "pullRequestId" "commitOID"])))
                          (is (str/starts-with? (get input "body") "LGTM")))))
               (.finally done)))))

;; The token may be shared, so a pending review can be someone else's draft.
(deftest submit-review-approve-refuses-with-pending-review-test
  (async done
         (let [calls (atom [])]
           (-> (submit! ["owner/repo"] (fake-github calls "PRR_pending") approve-opts)
               (.then (fn [{:keys [error]}]
                        (is (= :pending-review (:code (ex-data error))))
                        (is (empty? (mutations @calls)))))
               (.finally done)))))

;; The MCP handler passes :event nil when the caller omits it.
(deftest submit-review-without-event-submits-pending-as-comment-test
  (async done
         (let [calls (atom [])]
           (-> (submit! [] (fake-github calls "PRR_pending") {:body "nits" :event nil})
               (.then (fn [_]
                        (is (= "COMMENT" (get (mutation-input @calls "submitPullRequestReview(") "event")))))
               (.finally done)))))

;; The push goes where the PR's head lives, which for a fork isn't the
;; session's repo, and is chosen by GitHub, not by the caller's origin. It's
;; still subject to the push whitelist.
(defn- request-review-pushing!
  "request-review! on an open PR whose head is `head-repo`/`head-branch`, with
   `whitelist` as :push-whitelist. Resolves to {:pushed args-or-nil :error e}."
  [whitelist head-repo head-branch]
  (let [original js/globalThis.fetch
        original-push pr/push-branch!
        original-get-value config/get-value
        pushed (atom nil)
        backend (github/create-github-backend "base" "repo" 1 "token")]
    (set! pr/push-branch! (fn [& args] (reset! pushed args) (js/Promise.resolve {:success true})))
    (set! config/get-value #(get {:push-whitelist whitelist} %))
    (set! js/globalThis.fetch
          (fn [_url _opts]
            (js/Promise.resolve
             #js {:ok true
                  :json #(js/Promise.resolve
                          (clj->js {:data {:repository {:pullRequest {:state "OPEN" :headRefName head-branch
                                                                      :headRepository (when head-repo {:nameWithOwner head-repo})}}}}))})))
    (-> (proto/request-review! backend {:repo-path "/some/repo"})
        (.then (fn [_] {:pushed @pushed}) (fn [e] {:pushed @pushed :error e}))
        (.finally (fn []
                    (set! js/globalThis.fetch original)
                    (set! pr/push-branch! original-push)
                    (set! config/get-value original-get-value))))))

(deftest request-review-pushes-to-the-prs-head-repo-test
  (async done
         (-> (request-review-pushing! {} "fork/repo" "feat")
             (.then (fn [{:keys [pushed error]}]
                      (is (nil? error))
                      (is (= ["/some/repo" "feat" "fork" "repo"] pushed))))
             (.finally done))))

(deftest request-review-push-respects-push-whitelist-test
  (async done
         (-> (request-review-pushing! {"*" ["claude/*"]} "fork/repo" "release")
             (.then (fn [{:keys [pushed error]}]
                      (is (= :permission-denied (:code (ex-data error))))
                      (is (nil? pushed))))
             (.finally done))))

;; Pushing to the base repo instead would create a branch the author never pushed there.
(deftest request-review-refuses-push-when-head-repo-is-gone-test
  (async done
         (-> (request-review-pushing! {} nil "feat")
             (.then (fn [{:keys [pushed error]}]
                      (is (= :head-repo-missing (:code (ex-data error))))
                      (is (nil? pushed))))
             (.finally done))))

;; A token without Checks: read gets a FORBIDDEN error per check-run context,
;; while the rollup state is still readable.
(def ^:private contexts-forbidden
  {:type "FORBIDDEN" :message "Resource not accessible by personal access token"
   :path ["repository" "pullRequest" "commits" "nodes" 0 "commit" "statusCheckRollup" "contexts" "nodes" 0]})

(defn- ci-status-with
  "get-ci-status against a fake GitHub answering the full CI query with
   `contexts-errors` (or an HTTP 502 for :http-502) and the state-only query
   with `state-errors`.
   Resolves to {:ci .. :error .. :queries n}."
  [contexts-errors state-errors]
  (let [original js/globalThis.fetch
        queries (atom 0)
        backend (github/create-github-backend "owner" "repo" 1 "token")
        rollup (fn [extra] {:repository {:pullRequest {:commits {:nodes [{:commit {:statusCheckRollup (merge {:state "SUCCESS"} extra)}}]}}}})]
    (set! js/globalThis.fetch
          (fn [_url opts]
            (swap! queries inc)
            (let [query (get (js->clj (js/JSON.parse (.-body opts))) "query")
                  contexts? (str/includes? query "contexts")
                  body (if contexts?
                         (cond-> {:data (rollup {:contexts {:nodes [nil]}})} (seq contexts-errors) (assoc :errors contexts-errors))
                         (cond-> {:data (rollup {})} (seq state-errors) (assoc :errors state-errors)))]
              (js/Promise.resolve
               (if (and contexts? (= :http-502 contexts-errors))
                 #js {:ok false :status 502 :text #(js/Promise.resolve "Bad Gateway")}
                 #js {:ok true :json #(js/Promise.resolve (clj->js body))})))))
    (-> (proto/get-ci-status backend)
        (.then (fn [ci] {:ci ci}) (fn [e] {:error e}))
        (.then #(assoc % :queries @queries))
        (.finally #(set! js/globalThis.fetch original)))))

(deftest get-ci-status-without-check-run-access-test
  (async done
         (-> (ci-status-with [contexts-forbidden] [])
             (.then (fn [{:keys [ci queries]}]
                      (is (= {:state :success :checks []
                              :checks-unavailable "Resource not accessible by personal access token"}
                             ci))
                      (is (= 2 queries))))
             (.finally done))))

(deftest get-ci-status-propagates-other-errors-test
  (async done
         (-> (reduce (fn [p [contexts-errors state-errors queries]]
                       (-> p
                           (.then #(ci-status-with contexts-errors state-errors))
                           (.then (fn [result]
                                    (is (some? (:error result)) (pr-str contexts-errors state-errors))
                                    (is (= queries (:queries result)))))))
                     (js/Promise.resolve nil)
                     [;; not a refusal of the check-run contexts: no fallback
                      [[{:message "Something went wrong"}] [] 1]
                      [[contexts-forbidden {:message "Something went wrong"}] [] 1]
                      [:http-502 [] 1]
                      [[(dissoc contexts-forbidden :path)] [] 1]
                      [[(assoc contexts-forbidden :path ["repository"])] [] 1]
                      ;; the fallback fails too
                      [[contexts-forbidden] [{:message "Something went wrong"}] 2]])
             (.finally done))))
