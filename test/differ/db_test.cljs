(ns differ.db-test
  "Tests for database operations.
   Uses a separate test database to avoid affecting production data."
  (:require ["better-sqlite3" :as Database]
            ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is use-fixtures]]
            [differ.test-helpers :as helpers]
            [differ.util :as util]
            [differ.db :as db]
            [differ.boards :as boards]))

;; ============================================================================
;; Test Database Setup
;; Using test-helpers to create an isolated test database
;; ============================================================================

(def ^:dynamic *test-db* nil)

(defn with-test-db [f]
  (binding [*test-db* (helpers/init-test-db!)]
    (try
      (f)
      (finally
        (helpers/cleanup-test-db!)))))

(use-fixtures :each with-test-db)

;; ============================================================================
;; Direct Database Operation Helpers
;; These bypass the differ.db module and work directly with the test db
;; ============================================================================

(defn- row->session [^js row]
  (when row
    {:id (.-id row)
     :project (.-project row)
     :branch (.-branch row)
     :target-branch (.-target_branch row)
     :repo-path (.-repo_path row)
     :registered-files (js->clj (js/JSON.parse (.-registered_files row)))
     :manual-additions (js->clj (js/JSON.parse (.-manual_additions row)))
     :manual-removals (js->clj (js/JSON.parse (.-manual_removals row)))
     :created-at (.-created_at row)
     :updated-at (.-updated_at row)}))

(defn- row->comment [^js row]
  (when row
    {:id (.-id row)
     :session-id (.-session_id row)
     :parent-id (.-parent_id row)
     :file (.-file row)
     :line (.-line row)
     :line-content-hash (.-line_content_hash row)
     :text (.-text row)
     :author (.-author row)
     :resolved (= 1 (.-resolved row))
     :created-at (.-created_at row)
     :updated-at (.-updated_at row)}))

(defn- row->user [^js row]
  (when row
    {:id (.-id row)
     :email (.-email row)
     :name (.-name row)
     :api-key (.-api_key row)
     :created-at (.-created_at row)}))

(defn create-session! [{:keys [id project branch target-branch repo-path]}]
  (let [now (util/now-iso)
        ^js stmt (.prepare *test-db*
                           "INSERT INTO sessions (id, project, branch, target_branch, repo_path, created_at, updated_at)
                            VALUES (?, ?, ?, ?, ?, ?, ?)")]
    (.run stmt id project branch target-branch repo-path now now)
    (get-session id)))

(defn get-session [session-id]
  (let [^js stmt (.prepare *test-db* "SELECT * FROM sessions WHERE id = ?")]
    (row->session (.get stmt session-id))))

(defn list-sessions []
  (let [^js stmt (.prepare *test-db* "SELECT * FROM sessions ORDER BY updated_at DESC")]
    (mapv row->session (.all stmt))))

(defn update-session! [session-id updates]
  (let [session (get-session session-id)
        now (util/now-iso)
        ^js stmt (.prepare *test-db*
                           "UPDATE sessions SET
                            project = ?, target_branch = ?, repo_path = ?,
                            registered_files = ?, manual_additions = ?, manual_removals = ?,
                            updated_at = ? WHERE id = ?")]
    (.run stmt
          (or (:project updates) (:project session))
          (or (:target-branch updates) (:target-branch session))
          (or (:repo-path updates) (:repo-path session))
          (js/JSON.stringify (clj->js (or (:registered-files updates) (:registered-files session))))
          (js/JSON.stringify (clj->js (or (:manual-additions updates) (:manual-additions session))))
          (js/JSON.stringify (clj->js (or (:manual-removals updates) (:manual-removals session))))
          now
          session-id)
    (get-session session-id)))

(defn delete-session! [session-id]
  (let [^js stmt (.prepare *test-db* "DELETE FROM sessions WHERE id = ?")]
    (.run stmt session-id)))

(defn create-comment! [{:keys [session-id parent-id file line line-content-hash text author]}]
  (let [id (util/gen-uuid)
        now (util/now-iso)
        ^js stmt (.prepare *test-db*
                           "INSERT INTO comments (id, session_id, parent_id, file, line, line_content_hash, text, author, created_at, updated_at)
                            VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)")]
    (.run stmt id session-id parent-id file line line-content-hash text author now now)
    (get-comment id)))

(defn get-comment [comment-id]
  (let [^js stmt (.prepare *test-db* "SELECT * FROM comments WHERE id = ?")]
    (row->comment (.get stmt comment-id))))

(defn list-comments [session-id]
  (let [^js stmt (.prepare *test-db*
                           "SELECT * FROM comments WHERE session_id = ? ORDER BY created_at ASC")]
    (mapv row->comment (.all stmt session-id))))

(defn resolve-comment! [comment-id]
  (let [now (util/now-iso)
        ^js stmt (.prepare *test-db*
                           "UPDATE comments SET resolved = 1, updated_at = ? WHERE id = ?")]
    (.run stmt now comment-id)
    (get-comment comment-id)))

(defn unresolve-comment! [comment-id]
  (let [now (util/now-iso)
        ^js stmt (.prepare *test-db*
                           "UPDATE comments SET resolved = 0, updated_at = ? WHERE id = ?")]
    (.run stmt now comment-id)
    (get-comment comment-id)))

(defn create-user! [{:keys [email name api-key]}]
  (let [id (util/gen-uuid)
        now (util/now-iso)
        ^js stmt (.prepare *test-db*
                           "INSERT INTO users (id, email, name, api_key, created_at) VALUES (?, ?, ?, ?, ?)")]
    (.run stmt id email name api-key now)
    (get-user id)))

(defn get-user [user-id]
  (let [^js stmt (.prepare *test-db* "SELECT * FROM users WHERE id = ?")]
    (row->user (.get stmt user-id))))

(defn get-user-by-email [email]
  (let [^js stmt (.prepare *test-db* "SELECT * FROM users WHERE email = ?")]
    (row->user (.get stmt email))))

;; ============================================================================
;; Isolation Tests
;; ============================================================================

(deftest app-db-is-isolated-from-real-data-dir-test
  (testing "differ.db (used by app code under test) opens a temp db, never the real data dir"
    (let [real-db-path (path/join (os/homedir) ".local" "share" "differ" "review.db")
          app-db-path (.-name (db/db))]
      (is (not= real-db-path app-db-path))
      (is (str/starts-with? app-db-path (os/tmpdir))))))

(deftest app-db-is-fresh-per-test-test
  (testing "rows written through differ.db by one test are not visible to the next"
    (db/create-session! {:id "isolation-probe" :project "p" :branch "b"
                         :target-branch "main" :repo-path "/tmp/isolation-probe"})
    (helpers/init-test-db!)
    (is (nil? (db/get-session "isolation-probe")))))

;; ============================================================================
;; Session CRUD Tests
;; ============================================================================

(deftest create-session-test
  (testing "creates a session with required fields"
    (let [session (create-session! {:id "test-id"
                                    :project "my-project"
                                    :branch "main"
                                    :target-branch "develop"
                                    :repo-path "/tmp/repo"})]
      (is (= "test-id" (:id session)))
      (is (= "my-project" (:project session)))
      (is (= "main" (:branch session)))
      (is (= "develop" (:target-branch session)))
      (is (= "/tmp/repo" (:repo-path session)))
      (is (string? (:created-at session)))
      (is (string? (:updated-at session)))))

  (testing "initializes JSON fields to defaults"
    (let [session (create-session! {:id "test-id-2"
                                    :project "project"
                                    :branch "branch"
                                    :target-branch "main"
                                    :repo-path "/tmp"})]
      (is (= {} (:registered-files session)))
      (is (= [] (:manual-additions session)))
      (is (= [] (:manual-removals session))))))

(deftest get-session-test
  (testing "returns nil for non-existent session"
    (is (nil? (get-session "nonexistent"))))

  (testing "returns session by id"
    (create-session! {:id "find-me"
                      :project "project"
                      :branch "branch"
                      :target-branch "main"
                      :repo-path "/tmp"})
    (let [session (get-session "find-me")]
      (is (some? session))
      (is (= "find-me" (:id session))))))

(deftest list-sessions-test
  (testing "returns empty list when no sessions"
    (is (= [] (list-sessions))))

  (testing "returns all sessions"
    (create-session! {:id "s1" :project "p1" :branch "b1" :target-branch "main" :repo-path "/tmp"})
    (create-session! {:id "s2" :project "p2" :branch "b2" :target-branch "main" :repo-path "/tmp"})
    (let [sessions (list-sessions)]
      (is (= 2 (count sessions)))))

  (testing "orders by updated_at descending"
    ;; Clear sessions from previous testing blocks
    (let [^js del-stmt (.prepare *test-db* "DELETE FROM sessions")]
      (.run del-stmt))
    (create-session! {:id "old" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    ;; Explicitly backdate "old" session to ensure ordering
    (let [^js update-stmt (.prepare *test-db* "UPDATE sessions SET updated_at = ? WHERE id = ?")]
      (.run update-stmt "2020-01-01T00:00:00.000Z" "old"))
    (create-session! {:id "new" :project "p" :branch "b2" :target-branch "main" :repo-path "/tmp"})
    (let [sessions (list-sessions)]
      (is (= "new" (:id (first sessions)))))))

(deftest update-session-test
  (testing "updates session fields"
    (create-session! {:id "to-update"
                      :project "old-project"
                      :branch "branch"
                      :target-branch "main"
                      :repo-path "/old/path"})
    (let [updated (update-session! "to-update" {:project "new-project"
                                                :repo-path "/new/path"})]
      (is (= "new-project" (:project updated)))
      (is (= "/new/path" (:repo-path updated)))
      (is (= "branch" (:branch updated))))) ; unchanged field

  (testing "updates JSON fields"
    (create-session! {:id "json-update"
                      :project "p"
                      :branch "b"
                      :target-branch "main"
                      :repo-path "/tmp"})
    (let [updated (update-session! "json-update"
                                   {:registered-files {"agent1" ["file1.txt"]}
                                    :manual-additions ["extra.txt"]})]
      (is (= {"agent1" ["file1.txt"]} (:registered-files updated)))
      (is (= ["extra.txt"] (:manual-additions updated)))))

  (testing "updates updated-at timestamp"
    (create-session! {:id "timestamp-test"
                      :project "p"
                      :branch "b"
                      :target-branch "main"
                      :repo-path "/tmp"})
    (let [original (get-session "timestamp-test")
          _ (update-session! "timestamp-test" {:project "updated"})
          updated (get-session "timestamp-test")]
      ;; updated-at should be >= original (may be same if within same ms)
      (is (>= (compare (:updated-at updated) (:updated-at original)) 0)))))

(deftest delete-session-test
  (testing "deletes session"
    (create-session! {:id "to-delete"
                      :project "p"
                      :branch "b"
                      :target-branch "main"
                      :repo-path "/tmp"})
    (is (some? (get-session "to-delete")))
    (delete-session! "to-delete")
    (is (nil? (get-session "to-delete")))))

;; ============================================================================
;; Comment CRUD Tests
;; ============================================================================

(deftest create-comment-test
  (testing "creates a top-level comment"
    (create-session! {:id "session-1"
                      :project "p"
                      :branch "b"
                      :target-branch "main"
                      :repo-path "/tmp"})
    (let [comment (create-comment! {:session-id "session-1"
                                    :parent-id nil
                                    :file "src/main.cljs"
                                    :line 42
                                    :line-content-hash "abc123"
                                    :text "This needs review"
                                    :author "reviewer"})]
      (is (string? (:id comment)))
      (is (= "session-1" (:session-id comment)))
      (is (nil? (:parent-id comment)))
      (is (= "src/main.cljs" (:file comment)))
      (is (= 42 (:line comment)))
      (is (= "abc123" (:line-content-hash comment)))
      (is (= "This needs review" (:text comment)))
      (is (= "reviewer" (:author comment)))
      (is (false? (:resolved comment)))))

  (testing "creates a reply comment"
    (create-session! {:id "session-2"
                      :project "p"
                      :branch "b"
                      :target-branch "main"
                      :repo-path "/tmp"})
    (let [parent (create-comment! {:session-id "session-2"
                                   :parent-id nil
                                   :file "file.txt"
                                   :line 1
                                   :line-content-hash "hash"
                                   :text "Parent"
                                   :author "user1"})
          reply (create-comment! {:session-id "session-2"
                                  :parent-id (:id parent)
                                  :file "file.txt"
                                  :line 1
                                  :line-content-hash "hash"
                                  :text "Reply"
                                  :author "user2"})]
      (is (= (:id parent) (:parent-id reply))))))

(deftest get-comment-test
  (testing "returns nil for non-existent comment"
    (is (nil? (get-comment "nonexistent"))))

  (testing "returns comment by id"
    (create-session! {:id "s" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (let [created (create-comment! {:session-id "s"
                                    :file "f"
                                    :line 1
                                    :line-content-hash "h"
                                    :text "text"
                                    :author "a"})
          found (get-comment (:id created))]
      (is (= (:id created) (:id found))))))

(deftest list-comments-test
  (testing "returns empty list when no comments"
    (create-session! {:id "empty-session" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (is (= [] (list-comments "empty-session"))))

  (testing "returns comments for session"
    (create-session! {:id "with-comments" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (create-comment! {:session-id "with-comments" :file "f" :line 1 :line-content-hash "h" :text "c1" :author "a"})
    (create-comment! {:session-id "with-comments" :file "f" :line 2 :line-content-hash "h" :text "c2" :author "a"})
    (let [comments (list-comments "with-comments")]
      (is (= 2 (count comments)))))

  (testing "only returns comments for specified session"
    (create-session! {:id "s1" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (create-session! {:id "s2" :project "p" :branch "b2" :target-branch "main" :repo-path "/tmp"})
    (create-comment! {:session-id "s1" :file "f" :line 1 :line-content-hash "h" :text "in s1" :author "a"})
    (create-comment! {:session-id "s2" :file "f" :line 1 :line-content-hash "h" :text "in s2" :author "a"})
    (let [comments (list-comments "s1")]
      (is (= 1 (count comments)))
      (is (= "in s1" (:text (first comments)))))))

(deftest resolve-comment-test
  (testing "marks comment as resolved"
    (create-session! {:id "s" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (let [comment (create-comment! {:session-id "s" :file "f" :line 1 :line-content-hash "h" :text "t" :author "a"})
          resolved (resolve-comment! (:id comment))]
      (is (true? (:resolved resolved)))))

  (testing "updates updated-at timestamp"
    (create-session! {:id "s2" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (let [comment (create-comment! {:session-id "s2" :file "f" :line 1 :line-content-hash "h" :text "t" :author "a"})
          resolved (resolve-comment! (:id comment))]
      ;; updated-at should be >= original (may be same if within same ms)
      (is (>= (compare (:updated-at resolved) (:updated-at comment)) 0)))))

(deftest unresolve-comment-test
  (testing "marks comment as unresolved"
    (create-session! {:id "s" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (let [comment (create-comment! {:session-id "s" :file "f" :line 1 :line-content-hash "h" :text "t" :author "a"})
          _ (resolve-comment! (:id comment))
          unresolved (unresolve-comment! (:id comment))]
      (is (false? (:resolved unresolved))))))

;; ============================================================================
;; User CRUD Tests
;; ============================================================================

(deftest create-user-test
  (testing "creates a user"
    (let [user (create-user! {:email "test@example.com"
                              :name "Test User"
                              :api-key "api-key-123"})]
      (is (string? (:id user)))
      (is (= "test@example.com" (:email user)))
      (is (= "Test User" (:name user)))
      (is (= "api-key-123" (:api-key user)))
      (is (string? (:created-at user))))))

(deftest get-user-test
  (testing "returns nil for non-existent user"
    (is (nil? (get-user "nonexistent"))))

  (testing "returns user by id"
    (let [created (create-user! {:email "find@me.com" :name "Find Me"})
          found (get-user (:id created))]
      (is (= (:id created) (:id found))))))

(deftest get-user-by-email-test
  (testing "returns nil for non-existent email"
    (is (nil? (get-user-by-email "nonexistent@example.com"))))

  (testing "returns user by email"
    (create-user! {:email "unique@example.com" :name "Unique User"})
    (let [user (get-user-by-email "unique@example.com")]
      (is (some? user))
      (is (= "unique@example.com" (:email user))))))

;; ============================================================================
;; Count Unresolved Comments Tests
;; ============================================================================

(deftest count-unresolved-comments-test
  (testing "counts all unresolved comments"
    (db/create-session! {:id "count-session" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (is (= 0 (db/count-unresolved-comments "count-session")))
    (db/create-comment! {:session-id "count-session" :file "a.cljs" :line 1 :text "comment 1" :author "a"})
    (is (= 1 (db/count-unresolved-comments "count-session")))
    (db/create-comment! {:session-id "count-session" :file "b.cljs" :line 2 :text "comment 2" :author "a"})
    (is (= 2 (db/count-unresolved-comments "count-session"))))

  (testing "excludes resolved comments"
    (db/create-session! {:id "resolved-test" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (let [c1 (db/create-comment! {:session-id "resolved-test" :file "a.cljs" :line 1 :text "t" :author "a"})
          _ (db/create-comment! {:session-id "resolved-test" :file "a.cljs" :line 2 :text "t" :author "a"})]
      (db/resolve-comment! (:id c1))
      (is (= 1 (db/count-unresolved-comments "resolved-test")))))

  (testing "counts a thread once, not its replies"
    (db/create-session! {:id "reply-test" :project "p" :branch "b" :target-branch "main" :repo-path "/tmp"})
    (let [parent (db/create-comment! {:session-id "reply-test" :file "a.cljs" :line 1 :text "parent" :author "a"})]
      (db/create-comment! {:session-id "reply-test" :parent-id (:id parent) :file "a.cljs" :line 1 :text "reply" :author "a"})
      (is (= 1 (db/count-unresolved-comments "reply-test")))
      (db/resolve-comment! (:id parent))
      (is (= 0 (db/count-unresolved-comments "reply-test")) "replies of a resolved thread do not count"))))

;; ============================================================================
;; Board Status Tests - use boards-test fixture pattern
;; ============================================================================

(defn with-test-db-for-boards [f]
  (let [test-db (helpers/init-test-db!)]
    (reset! db/db-instance test-db)
    (try
      (f)
      (finally
        (reset! db/db-instance nil)
        (helpers/cleanup-test-db!)))))

(def expected-default-statuses
  ["pending" "needs_owner" "planning" "plan_review" "ready"
   "in_progress" "testing" "in_review" "done" "rejected"])

(deftest default-board-statuses-test
  (with-test-db-for-boards
    (fn []
      (testing "new boards get the full planning lifecycle"
        (let [board (boards/get-or-create-board! "/tmp/statuses-default-repo")]
          (is (= expected-default-statuses
                 (:statuses board))))))))

(deftest migrate-board-statuses-test
  (with-test-db-for-boards
    (fn []
      (testing "boards on the plain old default are rewritten"
        (let [^js stmt (.prepare (db/db)
                                 "INSERT INTO boards (id, repo_path, statuses, created_at, updated_at)
                                  VALUES (?, ?, ?, datetime('now'), datetime('now'))")]
          (.run stmt "old-board" "/tmp/old-default-repo"
                "[\"pending\",\"in_progress\",\"done\",\"rejected\",\"in_review\"]"))
        (db/migrate-board-statuses (db/db))
        (is (= expected-default-statuses
               (:statuses (boards/get-board "old-board")))))

      (testing "boards on the blocked-variant old default (real production DDL) are rewritten"
        (let [^js stmt (.prepare (db/db)
                                 "INSERT INTO boards (id, repo_path, statuses, created_at, updated_at)
                                  VALUES (?, ?, ?, datetime('now'), datetime('now'))")]
          (.run stmt "blocked-variant-board" "/tmp/blocked-variant-repo"
                "[\"pending\",\"in_progress\",\"done\",\"rejected\",\"blocked\",\"in_review\"]"))
        (db/migrate-board-statuses (db/db))
        (is (= expected-default-statuses
               (:statuses (boards/get-board "blocked-variant-board")))))

      (testing "boards on the planning-lifecycle default gain testing/needs_owner"
        (let [^js stmt (.prepare (db/db)
                                 "INSERT INTO boards (id, repo_path, statuses, created_at, updated_at)
                                  VALUES (?, ?, ?, datetime('now'), datetime('now'))")]
          (.run stmt "planning-board" "/tmp/planning-default-repo"
                "[\"pending\",\"planning\",\"plan_review\",\"ready\",\"in_progress\",\"in_review\",\"done\",\"rejected\"]"))
        (db/migrate-board-statuses (db/db))
        (is (= expected-default-statuses
               (:statuses (boards/get-board "planning-board")))))

      (testing "customized boards are untouched"
        (let [^js stmt (.prepare (db/db)
                                 "INSERT INTO boards (id, repo_path, statuses, created_at, updated_at)
                                  VALUES (?, ?, ?, datetime('now'), datetime('now'))")]
          (.run stmt "custom-board" "/tmp/custom-repo" "[\"todo\",\"doing\",\"done\"]"))
        (db/migrate-board-statuses (db/db))
        (is (= ["todo" "doing" "done"]
               (:statuses (boards/get-board "custom-board")))))

      (testing "migration is idempotent"
        (db/migrate-board-statuses (db/db))
        (db/migrate-board-statuses (db/db))
        (is (= expected-default-statuses
               (:statuses (boards/get-board "old-board"))))))))

(deftest migrate-board-statuses-clears-stale-workers-test
  (with-test-db-for-boards
    (fn []
      (let [^js board-stmt (.prepare (db/db)
                                     "INSERT INTO boards (id, repo_path, statuses, created_at, updated_at)
                                      VALUES (?, ?, ?, datetime('now'), datetime('now'))")]
        (.run board-stmt "stale-worker-board" "/tmp/stale-worker-repo"
              "[\"pending\",\"in_progress\",\"done\",\"rejected\",\"in_review\"]")
        (.run board-stmt "blocked-variant-board" "/tmp/blocked-variant-worker-repo"
              "[\"pending\",\"in_progress\",\"done\",\"rejected\",\"blocked\",\"in_review\"]")
        (.run board-stmt "custom-worker-board" "/tmp/custom-worker-repo"
              "[\"todo\",\"doing\",\"done\"]"))
      (let [^js task-stmt (.prepare (db/db)
                                    "INSERT INTO tasks (id, board_id, title, status, worker_name, worker_id, created_at, updated_at)
                                     VALUES (?, ?, ?, ?, ?, ?, datetime('now'), datetime('now'))")]
        ;; stale-worker-board: pending/in_review rows with a leftover worker
        ;; (old lifecycle never cleared these) plus an in_progress row that
        ;; must keep its worker (genuinely claimed).
        (.run task-stmt "t-pending" "stale-worker-board" "Pending w/ stale worker" "pending" "old-agent" "w-old")
        (.run task-stmt "t-in-review" "stale-worker-board" "In review w/ stale worker" "in_review" "old-agent" "w-old")
        (.run task-stmt "t-in-progress" "stale-worker-board" "Actively claimed" "in_progress" "active-agent" "w-active")
        (.run task-stmt "t-done" "stale-worker-board" "Done, attribution kept" "done" "finisher" "w-finisher")
        ;; blocked-variant-board: the real production default; stale worker on a
        ;; pending row must also be cleared once this board is migrated.
        (.run task-stmt "t-bv-pending" "blocked-variant-board" "Pending on blocked-variant board" "pending" "old-agent" "w-old")
        ;; custom-worker-board: never touched by the migration at all.
        (.run task-stmt "t-custom" "custom-worker-board" "Custom board pending" "todo" "custom-agent" "w-custom"))

      (testing "migrating old-default boards clears stale workers on non-terminal, non-active statuses"
        (db/migrate-board-statuses (db/db))
        (is (nil? (:worker-name (boards/get-task "t-pending"))))
        (is (nil? (:worker-id (boards/get-task "t-pending"))))
        (is (nil? (:worker-name (boards/get-task "t-in-review"))))
        (is (nil? (:worker-id (boards/get-task "t-in-review")))))

      (testing "blocked-variant board is migrated and its stale worker cleared"
        (is (= expected-default-statuses
               (:statuses (boards/get-board "blocked-variant-board"))))
        (is (nil? (:worker-name (boards/get-task "t-bv-pending"))))
        (is (nil? (:worker-id (boards/get-task "t-bv-pending")))))

      (testing "in_progress keeps its worker (genuinely claimed)"
        (is (= "active-agent" (:worker-name (boards/get-task "t-in-progress"))))
        (is (= "w-active" (:worker-id (boards/get-task "t-in-progress")))))

      (testing "done keeps its worker (attribution, never claimable anyway)"
        (is (= "finisher" (:worker-name (boards/get-task "t-done")))))

      (testing "custom-status boards are untouched"
        (is (= "custom-agent" (:worker-name (boards/get-task "t-custom")))))

      (testing "idempotence: re-running after a post-migration claim does not clear it"
        (let [claimed (boards/take-task! {:task-id "t-pending"
                                          :status "pending"
                                          :move-to "pending"
                                          :worker-name "new-agent"
                                          :worker-id "w-new"})]
          (is (= "new-agent" (:worker-name claimed))))
        (db/migrate-board-statuses (db/db))
        (is (= "new-agent" (:worker-name (boards/get-task "t-pending"))))))))

(deftest migrate-board-statuses-keeps-workers-on-planning-boards-test
  (with-test-db-for-boards
    (fn []
      (.run (.prepare (db/db)
                      "INSERT INTO boards (id, repo_path, statuses, created_at, updated_at)
                       VALUES (?, ?, ?, datetime('now'), datetime('now'))")
            "planning-board" "/tmp/planning-worker-repo"
            "[\"pending\",\"planning\",\"plan_review\",\"ready\",\"in_progress\",\"in_review\",\"done\",\"rejected\"]")
      (.run (.prepare (db/db)
                      "INSERT INTO tasks (id, board_id, title, status, worker_name, worker_id, created_at, updated_at)
                       VALUES (?, ?, ?, ?, ?, ?, datetime('now'), datetime('now'))")
            "t-planning" "planning-board" "Live planning claim" "planning" "planner" "w-plan")
      (db/migrate-board-statuses (db/db))
      (testing "per-phase claims under the planning lifecycle are live, not stale"
        (is (= "planner" (:worker-name (boards/get-task "t-planning"))))))))

(deftest run-migrations-adds-task-assignee-test
  (let [dir (helpers/create-temp-dir "differ-assignee-migration-test")
        raw-db (Database (str dir "/raw.db"))]
    (try
      (.exec raw-db "CREATE TABLE boards (id TEXT PRIMARY KEY, repo_path TEXT NOT NULL UNIQUE,
                       statuses TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     CREATE TABLE tasks (id TEXT PRIMARY KEY, board_id TEXT NOT NULL, title TEXT NOT NULL,
                       description TEXT, status TEXT NOT NULL DEFAULT 'pending', worker_name TEXT,
                       worker_id TEXT, persist INTEGER NOT NULL DEFAULT 0,
                       created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     INSERT INTO boards VALUES ('b1', '/tmp/r', '[]', 'x', 'x');
                     INSERT INTO tasks (id, board_id, title, created_at, updated_at)
                       VALUES ('t1', 'b1', 'old task', 'x', 'x');")
      (db/run-migrations! raw-db)
      (db/run-migrations! raw-db)
      (is (nil? (.-assignee (.get (.prepare raw-db "SELECT assignee FROM tasks WHERE id = 't1'")))))
      (finally
        (.close raw-db)
        (helpers/remove-dir dir)))))

(deftest run-migrations-adds-task-parent-and-commits-test
  (let [dir (helpers/create-temp-dir "differ-parent-migration-test")
        raw-db (Database (str dir "/raw.db"))]
    (try
      (.exec raw-db "CREATE TABLE boards (id TEXT PRIMARY KEY, repo_path TEXT NOT NULL UNIQUE,
                       statuses TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     CREATE TABLE tasks (id TEXT PRIMARY KEY, board_id TEXT NOT NULL, title TEXT NOT NULL,
                       description TEXT, status TEXT NOT NULL DEFAULT 'pending', worker_name TEXT,
                       worker_id TEXT, persist INTEGER NOT NULL DEFAULT 0,
                       created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     INSERT INTO boards VALUES ('b1', '/tmp/r', '[]', 'x', 'x');
                     INSERT INTO tasks (id, board_id, title, created_at, updated_at)
                       VALUES ('t1', 'b1', 'old task', 'x', 'x');")
      (db/run-migrations! raw-db)
      (db/run-migrations! raw-db)
      (is (nil? (.-parent_id (.get (.prepare raw-db "SELECT parent_id FROM tasks WHERE id = 't1'")))))
      (.run (.prepare raw-db "INSERT INTO task_commits (task_id, sha, created_at) VALUES ('t1', 'abcd123', 'x')"))
      (is (= "abcd123" (.-sha (.get (.prepare raw-db "SELECT sha FROM task_commits WHERE task_id = 't1'")))))
      (finally
        (.close raw-db)
        (helpers/remove-dir dir)))))

(deftest run-migrations-drops-unique-oauth-state-test
  (let [dir (helpers/create-temp-dir "differ-oauth-state-migration-test")
        raw-db (Database (str dir "/raw.db"))
        insert-state "INSERT INTO oauth_state (id, state, client_id, redirect_uri, expires_at, created_at)
                      VALUES (?, 'S', 'c1', 'http://localhost/cb', 'x', 'x')"]
    (try
      (.pragma raw-db "foreign_keys = ON")
      (.exec raw-db "CREATE TABLE users (id TEXT PRIMARY KEY, email TEXT UNIQUE NOT NULL, name TEXT,
                       api_key TEXT UNIQUE, created_at TEXT NOT NULL);
                     CREATE TABLE oauth_clients (client_id TEXT PRIMARY KEY, client_secret TEXT,
                       client_name TEXT, redirect_uris TEXT NOT NULL DEFAULT '[]', scope TEXT DEFAULT 'read',
                       client_uri TEXT, logo_uri TEXT, created_at TEXT NOT NULL);
                     CREATE TABLE oauth_state (id TEXT PRIMARY KEY, state TEXT UNIQUE NOT NULL,
                       client_id TEXT NOT NULL, redirect_uri TEXT NOT NULL,
                       redirect_uri_provided_explicitly INTEGER DEFAULT 0, code_challenge TEXT,
                       scopes TEXT DEFAULT '[]', code TEXT UNIQUE, user_id TEXT, stale INTEGER DEFAULT 0,
                       expires_at TEXT NOT NULL, created_at TEXT NOT NULL,
                       FOREIGN KEY (client_id) REFERENCES oauth_clients(client_id),
                       FOREIGN KEY (user_id) REFERENCES users(id));
                     CREATE TABLE oauth_access_tokens (id TEXT PRIMARY KEY, user_id TEXT NOT NULL,
                       oauth_state_id TEXT, expires_at TEXT NOT NULL, created_at TEXT NOT NULL,
                       FOREIGN KEY (user_id) REFERENCES users(id),
                       FOREIGN KEY (oauth_state_id) REFERENCES oauth_state(id));
                     INSERT INTO users (id, email, created_at) VALUES ('u1', 'a@b', 'x');
                     INSERT INTO oauth_clients (client_id, created_at) VALUES ('c1', 'x');")
      (.run (.prepare raw-db insert-state) "row1")
      (.exec raw-db "INSERT INTO oauth_access_tokens VALUES ('t1', 'u1', 'row1', 'x', 'x')")
      ;; Real databases carry orphans from before foreign keys were enforced;
      ;; they must not block the migration.
      (.pragma raw-db "foreign_keys = OFF")
      (.exec raw-db "INSERT INTO oauth_access_tokens VALUES ('orphan', 'deleted-user', NULL, 'x', 'x')")
      (.pragma raw-db "foreign_keys = ON")
      (is (thrown? js/Error (.run (.prepare raw-db insert-state) "row2")))
      (db/run-migrations! raw-db)
      (db/run-migrations! raw-db)
      (.run (.prepare raw-db insert-state) "row2")
      (is (= 2 (.-n (.get (.prepare raw-db "SELECT COUNT(*) AS n FROM oauth_state WHERE state = 'S'")))))
      (is (= "row1" (.-oauth_state_id (.get (.prepare raw-db "SELECT oauth_state_id FROM oauth_access_tokens")))))
      (is (= 1 (.pragma raw-db "foreign_keys" #js {:simple true})))
      (is (= [["oauth_access_tokens" "users"]]
             (mapv (fn [^js v] [(.-table v) (.-parent v)]) (.pragma raw-db "foreign_key_check"))))
      (finally
        (.close raw-db)
        (helpers/remove-dir dir)))))

;; ============================================================================
;; run-migrations! wiring test
;; Uses a raw better-sqlite3 Database (bypassing differ.db/init! and
;; test-helpers' pre-built schema) to prove the board-statuses migration is
;; actually reachable via the standard migration path, not just callable
;; directly.
;; ============================================================================

(deftest run-migrations-wires-board-statuses-migration-test
  (testing "run-migrations! rewrites old-default boards on a fresh raw database"
    (let [dir (helpers/create-temp-dir "differ-run-migrations-test")
          raw-db (Database (str dir "/raw.db"))]
      (try
        ;; Pre-seed a board on the old default, using the shared kanban DDL
        ;; (public, same constant production uses) so the schema matches.
        (.exec raw-db db/kanban-ddl)
        (let [^js stmt (.prepare raw-db
                                 "INSERT INTO boards (id, repo_path, statuses, created_at, updated_at)
                                  VALUES (?, ?, ?, datetime('now'), datetime('now'))")]
          (.run stmt "raw-old-board" "/tmp/raw-old-default-repo"
                "[\"pending\",\"in_progress\",\"done\",\"rejected\",\"in_review\"]"))

        (db/run-migrations! raw-db)

        (let [^js row (.get (.prepare raw-db "SELECT statuses FROM boards WHERE id = ?")
                            "raw-old-board")]
          (is (= expected-default-statuses
                 (js->clj (js/JSON.parse (.-statuses row))))))
        (finally
          (.close raw-db)
          (helpers/remove-dir dir))))))

;; ============================================================================
;; get-or-create-board! must not rely on a (possibly stale) column DEFAULT.
;; Simulates a DB whose boards table was created by an older DDL carrying the
;; blocked-variant default, then asserts a freshly-created board still gets the
;; current status list because the INSERT sets statuses explicitly.
;; ============================================================================

(deftest get-or-create-board-ignores-stale-column-default-test
  (testing "new board gets current statuses even when the boards table DEFAULT is the old blocked-variant"
    (let [dir (helpers/create-temp-dir "differ-stale-default-test")
          raw-db (Database (str dir "/stale.db"))]
      (.pragma raw-db "foreign_keys = ON")
      ;; boards table created with the OLD blocked-variant column DEFAULT.
      (.exec raw-db "CREATE TABLE boards (
                       id TEXT PRIMARY KEY,
                       repo_path TEXT NOT NULL UNIQUE,
                       statuses TEXT NOT NULL DEFAULT '[\"pending\",\"in_progress\",\"done\",\"rejected\",\"blocked\",\"in_review\"]',
                       created_at TEXT NOT NULL DEFAULT (datetime('now')),
                       updated_at TEXT NOT NULL DEFAULT (datetime('now'))
                     );")
      (reset! db/db-instance raw-db)
      (try
        (let [board (boards/get-or-create-board! "/tmp/stale-default-repo")]
          (is (= expected-default-statuses
                 (:statuses board))))
        (finally
          (reset! db/db-instance nil)
          (.close raw-db)
          (helpers/remove-dir dir))))))

;; ============================================================================
;; Task priority/tags migration: a DB whose tasks table predates the priority
;; column must gain it (defaulting existing rows to 0) plus the task_tags table.
;; ============================================================================

(deftest run-migrations-adds-task-priority-and-tags-test
  (let [dir (helpers/create-temp-dir "differ-priority-migration-test")
        raw-db (Database (str dir "/raw.db"))]
    (try
      (.exec raw-db "CREATE TABLE boards (id TEXT PRIMARY KEY, repo_path TEXT NOT NULL UNIQUE,
                       statuses TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     CREATE TABLE tasks (id TEXT PRIMARY KEY, board_id TEXT NOT NULL, title TEXT NOT NULL,
                       description TEXT, status TEXT NOT NULL DEFAULT 'pending', worker_name TEXT,
                       worker_id TEXT, persist INTEGER NOT NULL DEFAULT 0,
                       created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     INSERT INTO boards VALUES ('b1', '/tmp/r', '[]', 'x', 'x');
                     INSERT INTO tasks (id, board_id, title, created_at, updated_at)
                       VALUES ('t1', 'b1', 'old task', 'x', 'x');")
      (db/run-migrations! raw-db)
      (db/run-migrations! raw-db)
      (is (= 0 (.-priority (.get (.prepare raw-db "SELECT priority FROM tasks WHERE id = 't1'")))))
      (.run (.prepare raw-db "INSERT INTO task_tags (task_id, tag) VALUES ('t1', 'legacy')"))
      (is (= "legacy" (.-tag (.get (.prepare raw-db "SELECT tag FROM task_tags WHERE task_id = 't1'")))))
      (finally
        (.close raw-db)
        (helpers/remove-dir dir)))))

;; ============================================================================
;; Task checklist migration: existing DBs gain the task_checklist table.
;; ============================================================================

(deftest run-migrations-adds-task-checklist-test
  (let [dir (helpers/create-temp-dir "differ-checklist-migration-test")
        raw-db (Database (str dir "/raw.db"))]
    (try
      (.exec raw-db "CREATE TABLE boards (id TEXT PRIMARY KEY, repo_path TEXT NOT NULL UNIQUE,
                       statuses TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     CREATE TABLE tasks (id TEXT PRIMARY KEY, board_id TEXT NOT NULL, title TEXT NOT NULL,
                       description TEXT, status TEXT NOT NULL DEFAULT 'pending', worker_name TEXT,
                       worker_id TEXT, persist INTEGER NOT NULL DEFAULT 0,
                       created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     INSERT INTO boards VALUES ('b1', '/tmp/r', '[]', 'x', 'x');
                     INSERT INTO tasks (id, board_id, title, created_at, updated_at)
                       VALUES ('t1', 'b1', 'old task', 'x', 'x');")
      (db/run-migrations! raw-db)
      (.run (.prepare raw-db "INSERT INTO task_checklist (task_id, item, position) VALUES ('t1', 'unit', 0)"))
      (is (= 0 (.-done (.get (.prepare raw-db "SELECT done FROM task_checklist WHERE task_id = 't1'")))))
      (finally
        (.close raw-db)
        (helpers/remove-dir dir)))))

(deftest run-migrations-adds-task-status-events-test
  (let [dir (helpers/create-temp-dir "differ-status-events-migration-test")
        raw-db (Database (str dir "/raw.db"))]
    (try
      (.exec raw-db "CREATE TABLE boards (id TEXT PRIMARY KEY, repo_path TEXT NOT NULL UNIQUE,
                       statuses TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     CREATE TABLE tasks (id TEXT PRIMARY KEY, board_id TEXT NOT NULL, title TEXT NOT NULL,
                       description TEXT, status TEXT NOT NULL DEFAULT 'pending', worker_name TEXT,
                       worker_id TEXT, persist INTEGER NOT NULL DEFAULT 0,
                       created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     INSERT INTO boards VALUES ('b1', '/tmp/r', '[]', 'x', 'x');
                     INSERT INTO tasks (id, board_id, title, created_at, updated_at)
                       VALUES ('t1', 'b1', 'old task', 'x', 'x');")
      (db/run-migrations! raw-db)
      (.run (.prepare raw-db "INSERT INTO task_status_events (id, task_id, board_id, from_status, to_status, worker_name, created_at)
                              VALUES ('e1', 't1', 'b1', NULL, 'pending', NULL, 'x')"))
      (is (= "pending" (.-to_status (.get (.prepare raw-db "SELECT to_status FROM task_status_events WHERE id = 'e1'")))))
      (is (some? (.get (.prepare raw-db "SELECT name FROM sqlite_master WHERE type = 'index' AND name = 'idx_task_status_events_board_time'"))))
      (finally
        (.close raw-db)
        (helpers/remove-dir dir)))))

(deftest run-migrations-adds-claimer-active-test
  (let [dir (helpers/create-temp-dir "differ-claimer-active-migration-test")
        raw-db (Database (str dir "/raw.db"))]
    (try
      (.exec raw-db "CREATE TABLE boards (id TEXT PRIMARY KEY, repo_path TEXT NOT NULL UNIQUE,
                       statuses TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     CREATE TABLE tasks (id TEXT PRIMARY KEY, board_id TEXT NOT NULL, title TEXT NOT NULL,
                       description TEXT, status TEXT NOT NULL DEFAULT 'pending', worker_name TEXT,
                       worker_id TEXT, persist INTEGER NOT NULL DEFAULT 0,
                       created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
                     INSERT INTO boards VALUES ('b1', '/tmp/r', '[]', 'x', 'x');
                     INSERT INTO tasks (id, board_id, title, worker_name, created_at, updated_at)
                       VALUES ('t1', 'b1', 'claimed', 'alice', 'x', 'u1');
                     INSERT INTO tasks (id, board_id, title, created_at, updated_at)
                       VALUES ('t2', 'b1', 'free', 'x', 'u2');")
      (db/run-migrations! raw-db)
      (is (= "u1" (.-claimer_active_at (.get (.prepare raw-db "SELECT claimer_active_at FROM tasks WHERE id = 't1'")))))
      (is (nil? (.-claimer_active_at (.get (.prepare raw-db "SELECT claimer_active_at FROM tasks WHERE id = 't2'")))))
      (.run (.prepare raw-db "INSERT INTO task_claim_events (id, task_id, worker_name, event, created_at)
                              VALUES ('c1', 't1', 'alice', 'claimed', 'x')"))
      (finally
        (.close raw-db)
        (helpers/remove-dir dir)))))

(deftest run-migrations-rekeys-detached-sessions-test
  (let [dir (helpers/create-temp-dir "differ-detached-migration-test")
        checkout (str dir "/wt")
        raw-db (Database (str dir "/raw.db"))
        old-id (fn [project] (str "local:" (util/session-id project "HEAD")))
        new-id (fn [project path]
                 (str "local:" (util/session-id project
                                                (util/detached-key-branch (fs/realpathSync path)))))
        insert-session! (fn [id project]
                          (.run (.prepare raw-db "INSERT INTO sessions (id, session_type, project, branch,
                                                    target_branch, repo_path, created_at, updated_at)
                                                  VALUES (?, 'local', ?, 'HEAD', 'main', ?, 'x', 'x')")
                                id project checkout))
        session-of (fn [comment-id]
                     (.-session_id (.get (.prepare raw-db "SELECT session_id FROM comments WHERE id = ?")
                                         comment-id)))
        branch-id (str "local:" (util/session-id "r" "main"))
        github-id "github:o/r:1"
        row-of (fn [id] (js->clj (.get (.prepare raw-db "SELECT * FROM sessions WHERE id = ?") id)))]
    (try
      (fs/mkdirSync checkout)
      (.pragma raw-db "foreign_keys = ON")
      (db/run-migrations! raw-db)
      ;; p: old shared id, gets re-keyed. q: old id, but the new id already exists.
      (insert-session! (old-id "p") "p")
      (insert-session! (old-id "q") "q")
      (insert-session! (new-id "q" checkout) "q")
      ;; decoys: a local branch session and a GitHub PR session, never re-keyed
      (.run (.prepare raw-db "INSERT INTO sessions (id, session_type, project, branch,
                                target_branch, repo_path, created_at, updated_at)
                              VALUES (?, 'local', 'r', 'main', 'main', ?, 'x', 'x')")
            branch-id checkout)
      (.run (.prepare raw-db "INSERT INTO sessions (id, session_type, project, branch, target_branch,
                                repo_path, github_owner, github_repo, github_pr_number,
                                created_at, updated_at)
                              VALUES (?, 'github', 'o/r', 'feature', 'main',
                                      'https://github.com/o/r', 'o', 'r', 1, 'x', 'x')")
            github-id)
      (.exec raw-db (str "INSERT INTO comments (id, session_id, text, author, created_at, updated_at)
                          VALUES ('c1', '" (old-id "p") "', 't', 'a', 'x', 'x'),
                                 ('c2', '" (old-id "q") "', 't', 'a', 'x', 'x'),
                                 ('c3', '" branch-id "', 't', 'a', 'x', 'x'),
                                 ('c4', '" github-id "', 't', 'a', 'x', 'x')"))
      (let [decoys-before (mapv row-of [branch-id github-id])]
        (db/run-migrations! raw-db)
        (db/run-migrations! raw-db)
        (is (= decoys-before (mapv row-of [branch-id github-id]))
            "branch and GitHub sessions are left as they are"))
      (let [ids (set (map #(.-id %) (.all (.prepare raw-db "SELECT id FROM sessions"))))]
        (is (= #{(new-id "p" checkout) (old-id "q") (new-id "q" checkout) branch-id github-id} ids))
        (is (= (new-id "p" checkout) (session-of "c1")) "comments follow the session")
        (is (= (old-id "q") (session-of "c2")) "a row whose new id is taken is left alone")
        (is (= branch-id (session-of "c3")) "branch session comments stay")
        (is (= github-id (session-of "c4")) "GitHub session comments stay"))
      (finally
        (.close raw-db)
        (helpers/remove-dir dir)))))
