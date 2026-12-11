(ns differ.test-watchdog-test
  (:require [clojure.test :refer [deftest is async]]
            [differ.test-watchdog :as watchdog]))

(deftest fires-with-the-running-test-name-test
  (async done
         (let [w (watchdog/create 10 (fn [test-name]
                                       (is (= "some.ns/slow-test" test-name))
                                       (done)))]
           (watchdog/begin! w "some.ns/slow-test"))))

(deftest finished-test-does-not-fire-test
  (async done
         (let [fired (atom nil)
               w (watchdog/create 10 #(reset! fired %))]
           (watchdog/begin! w "some.ns/quick-test")
           (watchdog/end! w)
           (js/setTimeout (fn []
                            (is (nil? @fired))
                            (is (nil? (watchdog/running w)))
                            (done))
                          30))))

(deftest running-names-the-unfinished-test-test
  (let [w (watchdog/create 60000 identity)]
    (watchdog/begin! w "some.ns/never-done")
    (is (= "some.ns/never-done" (watchdog/running w)))
    (watchdog/end! w)))
