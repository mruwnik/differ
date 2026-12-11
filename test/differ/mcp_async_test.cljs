(ns differ.mcp-async-test
  "Async end-to-end tests for MCP's `handle-method \"tools/call\"` path.

   Lives in its own ns so the fixture can use map form (`:before`/`:after`),
   which `cljs.test` requires for `(async done ...)` tests. The main
   `differ.mcp-test` ns uses a single-function fixture that binds dynamic
   vars around a DB-seeded test env — that form is incompatible with async
   tests, so async end-to-end tests that stub DB-facing fns (and therefore
   don't need the full env) go here."
  (:require [clojure.test :refer [deftest testing is use-fixtures async]]
            [differ.mcp :as mcp]
            [differ.boards :as boards]
            [differ.backend.protocol :as proto]
            [differ.db :as db]
            [differ.sessions :as sessions]
            [differ.oauth :as oauth]
            ["events" :refer [EventEmitter]]))

;; No shared env needed — each test stubs the boards fns it calls.
(use-fixtures :each
  {:before (fn [] nil)
   :after  (fn [] nil)})

(deftest tools-call-get-upstream-end-to-end-test
  (testing "handle-method \"tools/call\" composes validate-tool-args +
            handle-tool end to end for get_upstream: numeric-string :depth
            is coerced, snake_case fields become kebab-case keywords, and
            the returned Promise resolves to a well-formed MCP tool result
            (content block, no :isError flag).

            This is the regression guard against someone dropping
            validate-tool-args from the tools/call path for these tools —
            the R1 review surfaced that none of the in-band tests
            exercised the Promise-returning dispatcher end to end."
    (async done
           (let [captured (atom nil)
                 done-called? (atom false)
                 finish! (fn [] (when (compare-and-set! done-called? false true) (done)))
                 result (with-redefs [boards/get-upstream (fn [tid opts]
                                                            (reset! captured {:task-id tid :opts opts})
                                                            [{:id "parent-1" :title "Parent" :depth 1}])]
                          (mcp/handle-method
                           "tools/call"
                           {:name "get_upstream"
                            :arguments {:task_id "x"
                                        :depth "2"  ;; numeric string — must be coerced to 2
                                        :fields ["title"]}}))]
             ;; Safety net: if the Promise-returning contract regresses and
             ;; handle-method throws synchronously or returns a non-thenable,
             ;; fire done after 5s with a loud failure rather than hanging
             ;; the test runner.
             (js/setTimeout
              (fn []
                (when-not @done-called?
                  (is false "tools/call handler did not resolve within 5s — possible sync throw or non-Promise return")
                  (finish!)))
              5000)
             (is (instance? js/Promise result))
             ;; Wrap in Promise.resolve so a non-Promise result degrades to a
             ;; rejected .then rather than throwing synchronously here.
             (-> (js/Promise.resolve result)
                 (.then (fn [r]
                          ;; Stub saw coerced args: integer :depth and
                          ;; kebab-case keywords for :fields.
                          (is (= "x" (:task-id @captured)))
                          (is (= 2 (get-in @captured [:opts :depth])))
                          (is (integer? (get-in @captured [:opts :depth])))
                          (is (= [:title] (get-in @captured [:opts :fields])))
                          ;; MCP tool result shape: content vector present,
                          ;; no :isError flag (or explicitly falsy).
                          (is (vector? (:content r)))
                          (is (seq (:content r)))
                          (is (= "text" (:type (first (:content r)))))
                          (is (not (:isError r)))
                          (finish!)))
                 (.catch (fn [err]
                           (is false (str "promise rejected: " err))
                           (finish!))))))))

;; The nil-event regression lived in this wiring, not the backend.
(deftest tools-call-submit-review-passes-args-to-backend-test
  (async done
         (let [captured (atom nil)
               backend (reify proto/ReviewBackend
                         (submit-review! [_ opts]
                           (reset! captured opts)
                           (js/Promise.resolve {:submitted true})))]
           (-> (with-redefs [db/get-session (constantly {:id "github:o/r:1"})
                             sessions/create-backend (constantly (js/Promise.resolve {:backend backend}))]
                 (mcp/handle-method "tools/call"
                                    {:name "submit_review"
                                     :arguments {:session_id "github:o/r:1"
                                                 :body "LGTM"
                                                 :commit_sha "0123456789abcdef0123456789abcdef01234567"}}))
               (.then (fn [_]
                        (is (= {:body "LGTM" :event nil
                                :commit-sha "0123456789abcdef0123456789abcdef01234567"}
                               (select-keys @captured [:body :event :commit-sha])))))
               (.catch #(is false (str "rejected: " %)))
               (.finally done)))))

(deftest take-task-empty-queue-is-a-status-not-an-error-test
  (with-redefs [boards/take-task! (constantly nil)]
    (is (= {:status "empty" :queue "in_review"}
           (mcp/handle-tool "take_task" {:repo-path "/tmp/r" :worker-name "w" :status "in_review"})))))

(defn- stub-board!
  "Stub the board fns take_task uses, claims answered in order from
   `claims`. set! rather than with-redefs: the retry runs after the body
   returns. Returns a fn restoring the originals."
  [claims]
  (let [originals [boards/get-board-by-repo boards/get-board boards/take-task!]
        remaining (atom claims)]
    (set! boards/get-board-by-repo (constantly {:id "b"}))
    (set! boards/get-board (constantly {:id "b" :repo-path "/tmp/r"}))
    (set! boards/take-task! (fn [_] (let [[t] @remaining] (swap! remaining rest) t)))
    #(let [[a b c] originals]
       (set! boards/get-board-by-repo a)
       (set! boards/get-board b)
       (set! boards/take-task! c))))

(deftest take-task-wait-claims-a-task-that-arrives-test
  (async done
         (let [restore! (stub-board! [nil {:id "t" :board-id "b"}])
               p (mcp/handle-tool "take_task" {:repo-path "/tmp/r" :worker-name "w" :wait-ms 5000})]
           (boards/notify-board-changed! "b")
           (-> p
               (.then #(is (= "t" (get-in % [:task :id]))))
               (.finally #(do (restore!) (done)))))))

(deftest take-task-wait-times-out-as-empty-test
  (async done
         (let [restore! (stub-board! [])]
           (-> (mcp/handle-tool "take_task" {:repo-path "/tmp/r" :worker-name "w" :wait-ms 20})
               (.then #(is (= {:status "empty" :queue "pending"} %)))
               (.finally #(do (restore!) (done)))))))

(deftest take-task-rejects-invalid-wait-ms-test
  (doseq [wait-ms ["5000" -1 1.5 true]]
    (with-redefs [boards/take-task! (fn [_] (throw (js/Error. "must not claim")))]
      (is (= {:error "wait_ms must be a non-negative integer"}
             (mcp/handle-tool "take_task" {:repo-path "/tmp/r" :worker-name "w" :wait-ms wait-ms}))))))

(deftest take-task-wait-stops-claiming-once-client-disconnects-test
  (async done
         (let [restore-board! (stub-board! [nil {:id "t" :board-id "b"}])
               verify-token oauth/verify-token
               res (EventEmitter.)
               req #js {:headers #js {:authorization "Bearer t"}
                        :body #js {:jsonrpc "2.0" :id 1 :method "tools/call"
                                   :params #js {:name "take_task"
                                                :arguments #js {:repo_path "/tmp/r" :worker_name "w" :wait_ms 5000}}}}
               responded (js/Promise. (fn [resolve]
                                        (set! (.-status res) (fn [_] res))
                                        (set! (.-json res) resolve)))]
           (set! oauth/verify-token (constantly true))
           (mcp/mcp-handler req res)
           (.emit res "close")
           (boards/notify-board-changed! "b")
           (-> responded
               (.then (fn [^js body]
                        (is (= {:status "empty" :queue "pending"}
                               (js->clj (js/JSON.parse (.-text (aget body "result" "content" 0)))
                                        :keywordize-keys true)))))
               (.finally #(do (set! oauth/verify-token verify-token)
                              (restore-board!)
                              (done)))))))

(deftest take-task-wait-releases-claim-made-as-client-disconnects-test
  (async done
         (let [restore-board! (stub-board! [{:id "t" :board-id "b" :assignee "w"}])
               take-task! boards/take-task!
               update-task! boards/update-task!
               aborted? (atom false)
               released (atom nil)]
           (set! boards/take-task! (fn [opts] (let [t (take-task! opts)] (reset! aborted? true) t)))
           (set! boards/update-task! (fn [id opts] (reset! released [id opts])))
           (-> (binding [mcp/*request-aborted?* #(deref aborted?)]
                 (mcp/handle-tool "take_task" {:repo-path "/tmp/r" :worker-name "w" :status "ready" :wait-ms 5000}))
               (.then (fn [r]
                        (is (= {:status "empty" :queue "ready"} r))
                        (is (= ["t" {:status "ready" :release true :assignee "w"
                                     :note "claim released: requester disconnected"}]
                               @released))))
               (.finally #(do (set! boards/update-task! update-task!)
                              (restore-board!)
                              (done)))))))
