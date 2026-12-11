(ns differ.test-runner
  "Test runner that requires all test namespaces."
  (:require [cljs.test :refer [run-tests]]
            [differ.test-helpers :as helpers]
            [differ.test-watchdog :as watchdog]
            ;; Require all test namespaces
            ;; Core tests
            [differ.util-test]
            [differ.schema-test]
            [differ.git-test]
            [differ.db-test]
            [differ.boards-test]
            [differ.sessions-test]
            [differ.comments-test]
            [differ.api-test]
            [differ.app-test]
            [differ.mcp-test]
            [differ.mcp-async-test]
            [differ.config-test]
            [differ.diff-test]
            [differ.watcher-test]
            [differ.push-permissions-test]
            [differ.pull-request-test]
            [differ.pull-request-push-test]
            [differ.sse-test]
            [differ.event-stream-test]
            [differ.github-api-test]
            [differ.github-events-test]
            [differ.github-oauth-test]
            [differ.github-oauth-async-test]
            [differ.session-events-test]
            [differ.oauth-test]
            [differ.gdocs-test]
            ;; Backend tests
            [differ.backend.protocol-test]
            [differ.backend.local-test]
            [differ.backend.local-diff-test]
            [differ.backend.github-test]
            ;; Client tests
            [differ.client.db-test]
            [differ.client.subs-test]
            [differ.client.highlight-test]
            [differ.client.events-test]
            [differ.client.task-filter-test]
            [differ.client.board-stats-test]
            [differ.client.board-dnd-test]
            [differ.client.theme-test]
            [differ.test-watchdog-test]))

(def test-timeout-ms
  (or (some-> js/process.env.TEST_TIMEOUT_MS js/parseInt) 30000))

(defonce run-ended? (atom false))

(defonce test-watchdog
  (watchdog/create test-timeout-ms
                   (fn [test-name]
                     (println (str "\nFAIL: " test-name " did not finish within " test-timeout-ms
                                   "ms (set TEST_TIMEOUT_MS to change)"))
                     (js/process.exit 1))))

(defmethod cljs.test/report [:cljs.test/default :begin-test-var] [{:keys [var]}]
  (let [{:keys [ns name]} (meta var)]
    (watchdog/begin! test-watchdog (str ns "/" name))))

(defmethod cljs.test/report [:cljs.test/default :end-test-var] [_]
  (watchdog/end! test-watchdog))

(defmethod cljs.test/report [:cljs.test/default :end-run-tests] [m]
  (reset! run-ended? true)
  (when-not (cljs.test/successful? m)
    (set! (.-exitCode js/process) 1)))

(defn- fail-unfinished-run []
  (when-not @run-ended?
    (println (str "\nFAIL: the run stopped before finishing: "
                  (or (watchdog/running test-watchdog) "no test running")
                  " never finished (async test without done?)"))
    (set! (.-exitCode js/process) 1)))

(defn main []
  ;; Never let app code under test open the real ~/.local/share/differ db,
  ;; even from namespaces whose fixtures don't call init-test-db!.
  (helpers/isolate-app-db! (helpers/create-temp-dir "differ-test-app-db"))
  (.on js/process "beforeExit" fail-unfinished-run)
  (run-tests
   ;; Core tests
   'differ.util-test
   'differ.schema-test
   'differ.git-test
   'differ.db-test
   'differ.boards-test
   'differ.sessions-test
   'differ.comments-test
   'differ.api-test
   'differ.app-test
   'differ.mcp-test
   'differ.mcp-async-test
   'differ.config-test
   'differ.diff-test
   'differ.watcher-test
   'differ.push-permissions-test
   'differ.pull-request-test
   'differ.sse-test
   'differ.event-stream-test
   'differ.github-api-test
   'differ.github-events-test
   'differ.github-oauth-test
   'differ.github-oauth-async-test
   'differ.session-events-test
   'differ.oauth-test
   'differ.gdocs-test
   ;; Backend tests
   'differ.backend.protocol-test
   'differ.backend.local-test
   'differ.backend.local-diff-test
   'differ.backend.github-test
   ;; Client tests
   'differ.client.db-test
   'differ.client.subs-test
   'differ.client.highlight-test
   'differ.client.events-test
   'differ.client.task-filter-test
   'differ.client.board-stats-test
   'differ.client.board-dnd-test
   'differ.client.theme-test
   'differ.test-watchdog-test))
