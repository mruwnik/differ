(ns differ.config
  "Configuration management.

   Reads from resources/config.edn (or the file DIFFER_CONFIG names) with
   sensible defaults.
   Environment variables override file config for secrets:
   - GITHUB_CLIENT_ID
   - GITHUB_CLIENT_SECRET
   - DIFFER_AUTH_USERNAME / DIFFER_AUTH_PASSWORD (optional login)

   Supports .env file in project root (takes precedence over process.env).

   Exposes config values for both server and client use."
  (:require ["path" :as path]
            ["fs" :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]))

;; Default configuration values
(def defaults
  {:port 8576
   :base-url "http://localhost:8576"  ;; Used in MCP responses and OAuth redirects

   ;; File display thresholds (client)
   :large-file-threshold 50000      ;; Characters - files larger require explicit load
   :line-count-threshold 400        ;; Diff lines - more than this requires explicit expand
   :context-expand-size 15          ;; Lines to expand at a time

   ;; Watcher settings (server)
   :watcher-debounce-ms 300         ;; Debounce file change events

   ;; Event stream — central ring buffer used by both github: and
   ;; session: scopes. Poll interval / grace are github-specific; the
   ;; buffer size is shared across all scopes.
   :event-stream
   {:buffer-size 10000}

   ;; GitHub poller (wait_for_event MCP tool, github: scope)
   :github-poller
   {:poll-interval-ms 30000
    :poller-grace-ms 300000}

   ;; Kanban boards. A worker's claim on a task lapses once the task has
   ;; had no activity (anything bumping its updated_at) for this long.
   :kanban
   {:claim-lease-hours 4}

   ;; Push whitelist - controls which repos/branches can be pushed
   ;; Empty map = all repos/branches allowed
   ;; Example: {"owner/repo" ["feature/*" "fix/*"], "myorg/*" ["*"]}
   :push-whitelist {}

   ;; Repos (wildcards allowed, e.g. "myorg/*") whose PRs submit_review may
   ;; approve. Empty = approving is disabled everywhere.
   :approve-whitelist []

   ;; GitHub token per repo: the first entry whose :repos match (wildcards
   ;; allowed) is the only token used for that repo, pushes included.
   ;; Unmatched repos use the tokens added through the web UI.
   ;; Example: [{:repos ["myorg/*"] :token "github_pat_..."}]
   :github-identities []})

(defonce ^:private config-cache (atom nil))

(defn- read-config-file
  "The EDN map in the DIFFER_CONFIG file, or resources/config.edn when that's
   unset; nil when the default file doesn't exist. Any other failure throws:
   running on the defaults would mean an allow-all :push-whitelist."
  []
  ;; NOTE: Uses js/__dirname which requires Node.js CommonJS mode.
  ;; If switching to ES modules, use import.meta.url instead.
  (let [explicit (not-empty (aget js/process.env "DIFFER_CONFIG"))
        file (or explicit (path/join (path/dirname js/__dirname) "resources" "config.edn"))]
    (when (or explicit (fs/existsSync file))
      (let [config (try
                     (edn/read-string (fs/readFileSync file "utf8"))
                     (catch :default e
                       (throw (ex-info (str "Can't read config " file ": " (ex-message e)) {:file file}))))]
        (when-not (map? config)
          (throw (ex-info (str "Config " file " must hold an EDN map") {:file file})))
        (when (and (seq (:github-identities config))
                   (pos? (bit-and (.-mode (fs/statSync file)) 8r077)))
          (js/console.warn file "holds GitHub tokens but is readable by other users; chmod 600 it"))
        config))))

(defn- env-var
  "Get environment variable value, returns nil if not set or empty."
  [name]
  (let [value (aget js/process.env name)]
    (when (and value (not= value ""))
      value)))

(defn- parse-env-line
  "Parse a single .env line. Returns [key value] or nil."
  [line]
  (let [trimmed (str/trim line)]
    (when (and (seq trimmed)
               (not (str/starts-with? trimmed "#")))
      (let [eq-idx (str/index-of trimmed "=")]
        (when (and eq-idx (pos? eq-idx))
          (let [key (str/trim (subs trimmed 0 eq-idx))
                raw-value (str/trim (subs trimmed (inc eq-idx)))
                ;; Strip surrounding quotes if present
                value (cond
                        (and (str/starts-with? raw-value "\"")
                             (str/ends-with? raw-value "\""))
                        (subs raw-value 1 (dec (count raw-value)))

                        (and (str/starts-with? raw-value "'")
                             (str/ends-with? raw-value "'"))
                        (subs raw-value 1 (dec (count raw-value)))

                        :else raw-value)]
            [key value]))))))

(defn- load-env-file
  "Load .env file from project root if it exists.
   Returns map of {key value} pairs."
  []
  (let [env-path (path/join (path/dirname js/__dirname) ".env")]
    (try
      (when (fs/existsSync env-path)
        (let [content (fs/readFileSync env-path "utf8")
              lines (str/split-lines content)]
          (->> lines
               (keep parse-env-line)
               (into {}))))
      (catch :default _
        nil))))

(defn- get-env
  "Get environment value, checking .env file first, then process.env."
  [env-file name]
  (or (get env-file name)
      (env-var name)))

(defn- merge-github-from-env
  "Merge GitHub credentials from .env file or environment variables.
   .env file takes precedence over process.env.
   env-file should be pre-loaded via load-env-file."
  [config env-file]
  (let [client-id (get-env env-file "GITHUB_CLIENT_ID")
        client-secret (get-env env-file "GITHUB_CLIENT_SECRET")]
    (if (or client-id client-secret)
      (update config :github merge
              (cond-> {}
                client-id (assoc :client-id client-id)
                client-secret (assoc :client-secret client-secret)))
      config)))

(defn- merge-auth-from-env
  "Merge optional login credentials from .env file or environment variables.
   Both DIFFER_AUTH_USERNAME and DIFFER_AUTH_PASSWORD must be set to enable
   authentication; a partial configuration is ignored (with a warning) so the
   server never silently starts half-protected.
   env-file should be pre-loaded via load-env-file."
  [config env-file]
  (let [;; Treat blank values (e.g. `DIFFER_AUTH_PASSWORD=` in .env, which is
        ;; preserved as "") as unset, so a half-configured server never starts
        ;; "enabled" with an empty password that would accept empty input. The
        ;; original (untrimmed) value is kept so credentials may contain spaces.
        raw-username (get-env env-file "DIFFER_AUTH_USERNAME")
        raw-password (get-env env-file "DIFFER_AUTH_PASSWORD")
        username (when-not (str/blank? raw-username) raw-username)
        password (when-not (str/blank? raw-password) raw-password)]
    (cond
      (and username password)
      (assoc config :auth {:username username :password password})

      (or username password)
      (do (js/console.warn
           "Both DIFFER_AUTH_USERNAME and DIFFER_AUTH_PASSWORD must be set to enable authentication; ignoring partial configuration.")
          config)

      :else config)))

(defn- patterns? [v]
  (and (sequential? v) (every? #(and (string? %) (not (str/blank? %))) v)))

(defn config-problems
  "Descriptions of malformed GitHub settings; empty when they're fine.
   A bare string where a vector belongs would otherwise be matched
   character by character, and \"*\" matches every repo."
  [{:keys [github-identities approve-whitelist push-whitelist]}]
  (cond-> []
    (not (and (sequential? github-identities)
              (every? #(and (map? %)
                            (seq (:repos %)) (patterns? (:repos %))
                            (string? (:token %)) (not (str/blank? (:token %))))
                      github-identities)))
    (conj ":github-identities must be a vector of {:repos [\"owner/repo\" ...] :token \"...\"}")

    (not (patterns? approve-whitelist))
    (conj ":approve-whitelist must be a vector of repo patterns")

    (not (and (map? push-whitelist)
              (every? (fn [[repo branches]] (and (string? repo) (seq branches) (patterns? branches)))
                      push-whitelist)))
    (conj ":push-whitelist must be a map of repo pattern to a vector of branch patterns")))

(defn get-config
  "Get merged configuration (defaults + config.edn + env vars).
   Environment variables override file config for secrets.
   Caches result after first read."
  []
  (if-let [cached @config-cache]
    cached
    (let [env-file (load-env-file)
          ;; Ignoring a deployment's PUSH_WHITELIST would silently allow every push
          removed (filter #(get-env env-file %) ["PUSH_WHITELIST" "APPROVE_WHITELIST"])
          merged (-> defaults
                     (merge (read-config-file))
                     (merge-github-from-env env-file)
                     (merge-auth-from-env env-file))
          problems (config-problems merged)]
      (when (seq removed)
        (throw (ex-info (str (str/join ", " removed) " no longer exist: set them in the EDN config file"
                             " (resources/config.edn, or the file DIFFER_CONFIG names)")
                        {:removed removed})))
      (when (seq problems)
        (throw (ex-info (str "Invalid config: " (str/join "; " problems)) {:problems problems})))
      (reset! config-cache merged)
      merged)))

(defn get-value
  "Get a specific config value."
  [key]
  (get (get-config) key))

(defn base-url
  "Get the configured base URL for the server.
   Used in MCP responses and OAuth redirects."
  []
  (:base-url (get-config)))

(defn auth-credentials
  "Returns {:username ... :password ...} when login is required, configured via
   the DIFFER_AUTH_USERNAME / DIFFER_AUTH_PASSWORD env vars (both must be set).
   Returns nil when authentication is disabled.
   Never exposed to the client (see client-config-keys)."
  []
  (:auth (get-config)))

(defn reload!
  "Force reload config from disk."
  []
  (reset! config-cache nil)
  (get-config))

;; Hot-reload hook: `config-cache` is `defonce` and survives hot-reloads,
;; which means new config keys added during dev (e.g. a renamed config
;; block) are invisible to the running process until you explicitly
;; restart it. Force a fresh read after every reload so dev code matches
;; runtime config. Discovered live: a stale cache from before an
;; `:event-stream` block rename caused `event-buffer-size` to silently
;; return nil, which then crashed `trim-to-capacity` and made every
;; `wait_for_event` look broken with no observable error.
(defn ^:dev/after-load reload-after-hot-reload! []
  (reload!))

;; ============================================================================
;; Event stream / GitHub poller config
;; ============================================================================

(defn- parse-int-env
  "Read and parse an env var as an integer. Returns nil if unset or invalid."
  [var-name]
  (when-let [raw (env-var var-name)]
    (let [n (js/parseInt raw 10)]
      (when-not (js/Number.isNaN n) n))))

(defn- nested-config-value
  "Read `[block-key config-key]` from the loaded config map, honoring an
   env-var override (integer)."
  [block-key config-key env-var-name]
  (or (parse-int-env env-var-name)
      (get-in (get-config) [block-key config-key])))

(defn event-buffer-size
  "Shared ring-buffer capacity for `differ.event-stream`. Applies to
   every scope (`github:...`, `session:...`, and any future producer)."
  []
  (nested-config-value :event-stream :buffer-size "DIFFER_EVENT_BUFFER_SIZE"))

(defn github-poll-interval-ms []
  (nested-config-value :github-poller :poll-interval-ms "DIFFER_GITHUB_POLL_INTERVAL_MS"))

(defn github-poller-grace-ms []
  (nested-config-value :github-poller :poller-grace-ms "DIFFER_GITHUB_POLLER_GRACE_MS"))

(defn claim-lease-hours
  "Hours without task activity after which a kanban claim lapses. Falls back
   to the default when a config.edn :kanban block omits it (blocks merge
   shallowly)."
  []
  (or (nested-config-value :kanban :claim-lease-hours "DIFFER_CLAIM_LEASE_HOURS")
      (get-in defaults [:kanban :claim-lease-hours])))

;; Client-safe config (values that can be exposed to the browser)
(def client-config-keys
  [:large-file-threshold
   :line-count-threshold
   :context-expand-size])

(defn client-config
  "Get config values safe to expose to the client."
  []
  (select-keys (get-config) client-config-keys))
