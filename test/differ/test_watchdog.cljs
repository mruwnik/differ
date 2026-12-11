(ns differ.test-watchdog
  "Per-test timer for the test runner. An async test that never calls
   `done` otherwise either drains node's event loop (node exits 0 before
   :end-run-tests) or hangs the run forever.")

(defn create
  "`on-timeout` gets the running test's name once it has run `timeout-ms`."
  [timeout-ms on-timeout]
  (atom {:timeout-ms timeout-ms :on-timeout on-timeout :running nil :timer nil}))

(defn end! [w]
  (some-> (:timer @w) js/clearTimeout)
  (swap! w assoc :running nil :timer nil))

(defn begin! [w test-name]
  (end! w)
  (let [{:keys [timeout-ms on-timeout]} @w
        ;; unref: a test that drained the event loop must still let node
        ;; reach beforeExit instead of idling until the timeout.
        timer (.unref (js/setTimeout #(on-timeout test-name) timeout-ms))]
    (swap! w assoc :running test-name :timer timer)))

(defn running [w]
  (:running @w))
