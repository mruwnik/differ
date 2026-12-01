(ns differ.config-test
  "Tests for configuration module."
  (:require [clojure.test :refer [deftest testing is are]]
            ["fs" :as fs]
            ["path" :as path]
            [differ.config :as config]
            [differ.test-helpers :as helpers]))

;; ============================================================================
;; defaults tests
;; ============================================================================

(deftest defaults-test
  (testing "defaults contains expected keys"
    (is (contains? config/defaults :port))
    (is (contains? config/defaults :large-file-threshold))
    (is (contains? config/defaults :line-count-threshold))
    (is (contains? config/defaults :context-expand-size))
    (is (contains? config/defaults :watcher-debounce-ms)))

  (testing "defaults values are reasonable types"
    (is (number? (:port config/defaults)))
    (is (number? (:large-file-threshold config/defaults)))
    (is (number? (:line-count-threshold config/defaults)))
    (is (number? (:context-expand-size config/defaults)))
    (is (number? (:watcher-debounce-ms config/defaults)))
    (is (pos? (:port config/defaults)))
    (is (pos? (:large-file-threshold config/defaults))))

  (testing "default port is in valid range"
    (let [port (:port config/defaults)]
      (is (>= port 1024))
      (is (<= port 65535)))))

;; ============================================================================
;; Event stream / GitHub poller config tests
;; ============================================================================

(deftest event-stream-defaults-test
  (testing "defaults contain :event-stream and :github-poller blocks"
    (is (contains? config/defaults :event-stream))
    (is (contains? config/defaults :github-poller))
    (let [es (:event-stream config/defaults)
          gh (:github-poller config/defaults)]
      (is (= 10000 (:buffer-size es)))
      (is (= 30000 (:poll-interval-ms gh)))
      (is (= 300000 (:poller-grace-ms gh))))))

(deftest event-buffer-size-returns-positive-int-test
  ;; Regression: a stale `defonce config-cache` from before the
  ;; `:event-stream` rename caused `event-buffer-size` to return nil
  ;; in the running server, which then crashed `trim-to-capacity`
  ;; silently and made `wait_for_event` look broken. Pin the contract.
  (testing "event-buffer-size returns a positive integer for a fresh config"
    (let [orig (aget js/process.env "DIFFER_EVENT_BUFFER_SIZE")]
      (try
        (js-delete js/process.env "DIFFER_EVENT_BUFFER_SIZE")
        (config/reload!)
        (let [v (config/event-buffer-size)]
          (is (integer? v) (str "expected integer, got " (pr-str v)))
          (is (pos? v) (str "expected positive, got " (pr-str v))))
        (finally
          (when orig (aset js/process.env "DIFFER_EVENT_BUFFER_SIZE" orig))
          (config/reload!))))))

(deftest github-poll-interval-ms-test
  (testing "returns the config value when env var is absent"
    (let [orig (aget js/process.env "DIFFER_GITHUB_POLL_INTERVAL_MS")]
      (try
        (js-delete js/process.env "DIFFER_GITHUB_POLL_INTERVAL_MS")
        (with-redefs [config/get-config
                      (fn [] {:github-poller {:poll-interval-ms 45000}})]
          (is (= 45000 (config/github-poll-interval-ms))))
        (finally
          (when orig (aset js/process.env "DIFFER_GITHUB_POLL_INTERVAL_MS" orig)))))))

(deftest github-poll-interval-env-override-test
  (testing "DIFFER_GITHUB_POLL_INTERVAL_MS env var overrides config"
    (let [orig (aget js/process.env "DIFFER_GITHUB_POLL_INTERVAL_MS")]
      (try
        (aset js/process.env "DIFFER_GITHUB_POLL_INTERVAL_MS" "5000")
        (with-redefs [config/get-config
                      (fn [] {:github-poller {:poll-interval-ms 30000}})]
          (is (= 5000 (config/github-poll-interval-ms))))
        (finally
          (if orig
            (aset js/process.env "DIFFER_GITHUB_POLL_INTERVAL_MS" orig)
            (js-delete js/process.env "DIFFER_GITHUB_POLL_INTERVAL_MS")))))))

(deftest github-poller-grace-ms-test
  (testing "returns config value and honors env override"
    (with-redefs [config/get-config
                  (fn [] {:github-poller {:poller-grace-ms 120000}})]
      (let [orig (aget js/process.env "DIFFER_GITHUB_POLLER_GRACE_MS")]
        (try
          (js-delete js/process.env "DIFFER_GITHUB_POLLER_GRACE_MS")
          (is (= 120000 (config/github-poller-grace-ms)))
          (aset js/process.env "DIFFER_GITHUB_POLLER_GRACE_MS" "99")
          (is (= 99 (config/github-poller-grace-ms)))
          (finally
            (if orig
              (aset js/process.env "DIFFER_GITHUB_POLLER_GRACE_MS" orig)
              (js-delete js/process.env "DIFFER_GITHUB_POLLER_GRACE_MS"))))))))

(deftest event-buffer-size-test
  (testing "returns config value and honors env override"
    (with-redefs [config/get-config
                  (fn [] {:event-stream {:buffer-size 2048}})]
      (let [orig (aget js/process.env "DIFFER_EVENT_BUFFER_SIZE")]
        (try
          (js-delete js/process.env "DIFFER_EVENT_BUFFER_SIZE")
          (is (= 2048 (config/event-buffer-size)))
          (aset js/process.env "DIFFER_EVENT_BUFFER_SIZE" "50")
          (is (= 50 (config/event-buffer-size)))
          (finally
            (if orig
              (aset js/process.env "DIFFER_EVENT_BUFFER_SIZE" orig)
              (js-delete js/process.env "DIFFER_EVENT_BUFFER_SIZE"))))))))

(deftest claim-lease-hours-test
  (let [orig (aget js/process.env "DIFFER_CLAIM_LEASE_HOURS")]
    (try
      (js-delete js/process.env "DIFFER_CLAIM_LEASE_HOURS")
      (testing "defaults to 4 hours"
        (is (= 4 (get-in config/defaults [:kanban :claim-lease-hours]))))
      (testing "returns the config value"
        (with-redefs [config/get-config (fn [] {:kanban {:claim-lease-hours 2}})]
          (is (= 2 (config/claim-lease-hours)))))
      (testing "falls back to the default when the config block omits it"
        (with-redefs [config/get-config (fn [] {:kanban {}})]
          (is (= 4 (config/claim-lease-hours)))))
      (testing "DIFFER_CLAIM_LEASE_HOURS env var overrides config"
        (aset js/process.env "DIFFER_CLAIM_LEASE_HOURS" "7")
        (with-redefs [config/get-config (fn [] {:kanban {:claim-lease-hours 2}})]
          (is (= 7 (config/claim-lease-hours)))))
      (finally
        (if orig
          (aset js/process.env "DIFFER_CLAIM_LEASE_HOURS" orig)
          (js-delete js/process.env "DIFFER_CLAIM_LEASE_HOURS"))))))

;; ============================================================================
;; client-config-keys tests
;; ============================================================================

(deftest client-config-keys-test
  (testing "client-config-keys is a vector"
    (is (vector? config/client-config-keys)))

  (testing "client-config-keys contains expected keys"
    (is (some #{:large-file-threshold} config/client-config-keys))
    (is (some #{:line-count-threshold} config/client-config-keys))
    (is (some #{:context-expand-size} config/client-config-keys)))

  (testing "client-config-keys excludes server-only keys"
    (is (not (some #{:port} config/client-config-keys)))
    (is (not (some #{:watcher-debounce-ms} config/client-config-keys)))))

;; ============================================================================
;; client-config tests
;; ============================================================================

(deftest client-config-test
  (testing "client-config returns a map"
    (is (map? (config/client-config))))

  (testing "client-config contains only client-safe keys"
    (let [cc (config/client-config)]
      (is (every? #(some #{%} config/client-config-keys) (keys cc)))))

  (testing "client-config excludes server keys"
    (let [cc (config/client-config)]
      (is (not (contains? cc :port)))
      (is (not (contains? cc :watcher-debounce-ms))))))

;; ============================================================================
;; get-config tests
;; ============================================================================

(deftest get-config-test
  (testing "get-config returns a map"
    (is (map? (config/get-config))))

  (testing "get-config includes defaults"
    (let [cfg (config/get-config)]
      (is (contains? cfg :port))
      (is (contains? cfg :large-file-threshold)))))

;; ============================================================================
;; get-value tests
;; ============================================================================

(deftest get-value-test
  (testing "get-value returns known config values"
    (is (number? (config/get-value :port)))
    (is (number? (config/get-value :large-file-threshold))))

  (testing "get-value returns nil for unknown keys"
    (is (nil? (config/get-value :nonexistent-key)))))

(deftest differ-config-env-test
  (testing "DIFFER_CONFIG points at the config file, merged over the defaults"
    (let [dir (helpers/create-temp-dir "differ-config")
          file (path/join dir "config.edn")]
      (fs/writeFileSync file (pr-str {:approve-whitelist ["EquiStamp/backoffice"]}))
      (try
        (aset js/process.env "DIFFER_CONFIG" file)
        (config/reload!)
        (is (= ["EquiStamp/backoffice"] (config/get-value :approve-whitelist)))
        (is (= (:port config/defaults) (config/get-value :port)))
        (finally
          (js-delete js/process.env "DIFFER_CONFIG")
          (config/reload!)
          (helpers/remove-dir dir))))))

(deftest config-problems-test
  (are [config problem?]
       (= problem? (boolean (seq (config/config-problems (merge config/defaults config)))))
    {}                                                          false
    {:github-identities [{:repos ["o/*" "*"] :token "t"}]}      false
    {:github-identities [{:repos "o/*" :token "t"}]}            true
    {:github-identities [{:repos [] :token "t"}]}               true
    {:github-identities [{:repos [""] :token "t"}]}             true
    {:github-identities [{:repos ["o/r"]}]}                     true
    {:github-identities [{:repos ["o/r"] :token " "}]}          true
    {:github-identities {:repos ["o/r"] :token "t"}}            true
    {:approve-whitelist ["o/r" "o/*"]}                          false
    {:approve-whitelist "*"}                                    true
    {:approve-whitelist [""]}                                   true
    {:push-whitelist {"o/*" ["claude/*"]}}                      false
    {:push-whitelist {"o/*" "claude/*"}}                        true
    {:push-whitelist ["o/*"]}                                   true))

;; Silently ignoring a deployment's PUSH_WHITELIST would allow every push.
(deftest removed-env-vars-fail-loudly-test
  (are [env-var]
       (try
         (aset js/process.env env-var "[]")
         (config/reload!)
         false
         (catch :default e
           (boolean (re-find #"DIFFER_CONFIG" (ex-message e))))
         (finally
           (js-delete js/process.env env-var)
           (config/reload!)))
    "PUSH_WHITELIST"
    "APPROVE_WHITELIST"))

;; Running on defaults would mean an allow-all :push-whitelist.
(deftest unreadable-differ-config-fails-loudly-test
  (let [dir (helpers/create-temp-dir "differ-config")]
    (fs/writeFileSync (path/join dir "broken.edn") "{:push-whitelist {")
    (fs/writeFileSync (path/join dir "vector.edn") "[:push-whitelist {}]")
    (are [file]
         (try
           (aset js/process.env "DIFFER_CONFIG" (path/join dir file))
           (config/reload!)
           false
           (catch :default _ true)
           (finally
             (js-delete js/process.env "DIFFER_CONFIG")
             (config/reload!)))
      "missing.edn"
      "broken.edn"
      "vector.edn")
    (helpers/remove-dir dir)))
