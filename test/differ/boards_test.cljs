(ns differ.boards-test
  "Tests for kanban board, task, and note CRUD operations."
  (:require [clojure.test :refer [deftest testing is are use-fixtures]]
            [differ.test-helpers :as helpers]
            [differ.boards :as boards]
            [differ.config :as config]
            [differ.db :as db]
            [differ.util :as util]))

;; ============================================================================
;; Test Database Setup
;; Patch differ.db/db-instance to use the test database
;; ============================================================================

(defn with-test-db [f]
  (let [test-db (helpers/init-test-db!)]
    (reset! db/db-instance test-db)
    (try
      (f)
      (finally
        (reset! db/db-instance nil)
        (helpers/cleanup-test-db!)))))

(use-fixtures :each with-test-db)

;; ============================================================================
;; Board Creation Tests
;; ============================================================================

(deftest get-or-create-board-test
  (testing "creates a new board for a repo path"
    (let [board (boards/get-or-create-board! "/tmp/my-repo")]
      (is (string? (:id board)))
      (is (= "/tmp/my-repo" (:repo-path board)))
      (is (vector? (:statuses board)))
      (is (some #{"pending"} (:statuses board)))
      (is (some #{"in_progress"} (:statuses board)))
      (is (some #{"done"} (:statuses board)))
      (is (string? (:created-at board)))
      (is (string? (:updated-at board)))))

  (testing "returns existing board on second call"
    (let [board1 (boards/get-or-create-board! "/tmp/existing-repo")
          board2 (boards/get-or-create-board! "/tmp/existing-repo")]
      (is (= (:id board1) (:id board2)))
      (is (= (:created-at board1) (:created-at board2))))))

(deftest get-board-test
  (testing "returns nil for non-existent board"
    (is (nil? (boards/get-board "nonexistent"))))

  (testing "returns board by ID"
    (let [board (boards/get-or-create-board! "/tmp/find-me")]
      (is (= board (boards/get-board (:id board)))))))

(deftest get-board-by-repo-test
  (testing "returns nil for non-existent repo"
    (is (nil? (boards/get-board-by-repo "/no/such/repo"))))

  (testing "returns board by repo path"
    (let [board (boards/get-or-create-board! "/tmp/by-repo")]
      (is (= (:id board) (:id (boards/get-board-by-repo "/tmp/by-repo")))))))

(deftest list-boards-test
  (testing "returns empty list when no boards"
    (is (= [] (boards/list-boards))))

  (testing "returns all boards"
    (let [b1 (boards/get-or-create-board! "/tmp/repo-1")
          b2 (boards/get-or-create-board! "/tmp/repo-2")]
      (let [all-boards (boards/list-boards)
            ids (set (map :id all-boards))]
        (is (= 2 (count all-boards)))
        (is (contains? ids (:id b1)))
        (is (contains? ids (:id b2)))))))

;; ============================================================================
;; Task Creation Tests
;; ============================================================================

(deftest create-task-test
  (testing "creates task with correct fields"
    (let [task (boards/create-task! {:repo-path "/tmp/task-repo"
                                     :title "Fix bug"
                                     :description "There is a bug"})]
      (is (string? (:id task)))
      (is (string? (:board-id task)))
      (is (= "Fix bug" (:title task)))
      (is (= "There is a bug" (:description task)))
      (is (= "pending" (:status task)))
      (is (nil? (:worker-name task)))
      (is (nil? (:worker-id task)))
      (is (false? (:persist task)))
      (is (string? (:created-at task)))
      (is (string? (:updated-at task)))))

  (testing "auto-creates board for repo"
    (let [task (boards/create-task! {:repo-path "/tmp/auto-board"
                                     :title "New task"})
          board (boards/get-board-by-repo "/tmp/auto-board")]
      (is (some? board))
      (is (= (:board-id task) (:id board)))))

  (testing "reuses existing board"
    (let [board (boards/get-or-create-board! "/tmp/shared-board")
          task (boards/create-task! {:repo-path "/tmp/shared-board"
                                     :title "Task on shared board"})]
      (is (= (:id board) (:board-id task)))))

  (testing "creates task with nil description"
    (let [task (boards/create-task! {:repo-path "/tmp/no-desc"
                                     :title "No description"})]
      (is (nil? (:description task))))))

;; ============================================================================
;; Take Task Tests
;; ============================================================================

(deftest take-task-test
  (testing "claims a pending task"
    (let [task (boards/create-task! {:repo-path "/tmp/take-repo"
                                     :title "Available task"})
          taken (boards/take-task! {:task-id (:id task)
                                    :worker-name "agent-1"
                                    :worker-id "w-001"})]
      (is (= "in_progress" (:status taken)))
      (is (= "agent-1" (:worker-name taken)))
      (is (= "w-001" (:worker-id taken)))))

  (testing "fails on non-pending task"
    (let [task (boards/create-task! {:repo-path "/tmp/take-repo"
                                     :title "Already taken"})
          _ (boards/take-task! {:task-id (:id task)
                                :worker-name "agent-1"
                                :worker-id "w-001"})]
      (is (thrown-with-msg? js/Error #"not in queue"
                            (boards/take-task! {:task-id (:id task)
                                                :worker-name "agent-2"
                                                :worker-id "w-002"})))))

  (testing "fails on non-existent task"
    (is (thrown-with-msg? js/Error #"not found"
                          (boards/take-task! {:task-id "no-such-task"
                                              :worker-name "agent"
                                              :worker-id "w"}))))

  (testing "adds note when provided"
    (let [task (boards/create-task! {:repo-path "/tmp/take-repo"
                                     :title "Task with take note"})
          _ (boards/take-task! {:task-id (:id task)
                                :worker-name "agent-1"
                                :worker-id "w-001"
                                :note "Starting work on this"})
          notes (boards/list-notes (:id task))]
      (is (= 1 (count notes)))
      (is (= "Starting work on this" (:content (first notes))))
      (is (= "agent-1" (:author (first notes))))))

  (testing "auto-assigns first available task when task-id omitted"
    (let [t1 (boards/create-task! {:repo-path "/tmp/auto-repo" :title "First task"})
          _t2 (boards/create-task! {:repo-path "/tmp/auto-repo" :title "Second task"})
          taken (boards/take-task! {:repo-path "/tmp/auto-repo"
                                    :worker-name "auto-agent"
                                    :worker-id "w-auto"})]
      (is (= (:id t1) (:id taken)))
      (is (= "in_progress" (:status taken)))
      (is (= "auto-agent" (:worker-name taken)))))

  (testing "auto-assign skips blocked tasks"
    (let [blocker (boards/create-task! {:repo-path "/tmp/auto-blocked" :title "Blocker"})
          _blocked (boards/create-task! {:repo-path "/tmp/auto-blocked" :title "Blocked"
                                         :blocked-by [(:id blocker)]})
          _free (boards/create-task! {:repo-path "/tmp/auto-blocked" :title "Free task"})
          taken (boards/take-task! {:repo-path "/tmp/auto-blocked"
                                    :worker-name "agent"
                                    :worker-id "w"})]
      ;; Should skip the blocked task and take blocker (first pending unblocked)
      (is (= (:id blocker) (:id taken)))))

  (testing "auto-assign returns nil when no available tasks"
    (let [task (boards/create-task! {:repo-path "/tmp/auto-empty" :title "Only task"})
          _ (boards/take-task! {:task-id (:id task)
                                :worker-name "agent"
                                :worker-id "w"})]
      (is (nil? (boards/take-task! {:repo-path "/tmp/auto-empty"
                                    :worker-name "agent-2"
                                    :worker-id "w2"})))))

  (testing "auto-assign fails when no board exists"
    (is (thrown-with-msg? js/Error #"No board found"
                          (boards/take-task! {:repo-path "/tmp/no-board-here"
                                              :worker-name "agent"
                                              :worker-id "w"}))))

  (testing "requires a non-blank worker-name"
    (let [task (boards/create-task! {:repo-path "/tmp/take-repo-no-worker"
                                     :title "Needs a worker name"})]
      (is (thrown-with-msg? js/Error #"worker-name is required"
                            (boards/take-task! {:task-id (:id task)
                                                :worker-id "w-001"})))
      (is (thrown-with-msg? js/Error #"worker-name is required"
                            (boards/take-task! {:task-id (:id task)
                                                :worker-name ""
                                                :worker-id "w-001"}))))))

(deftest take-task-queues-test
  (testing "pulls from a named queue and sets move-to status"
    (let [task (boards/create-task! {:repo-path "/tmp/queue-repo" :title "Planned task"})
          _ (boards/update-task! (:id task) {:status "ready"})
          taken (boards/take-task! {:repo-path "/tmp/queue-repo"
                                    :status "ready"
                                    :move-to "in_progress"
                                    :worker-name "impl-1"})]
      (is (= (:id task) (:id taken)))
      (is (= "in_progress" (:status taken)))
      (is (= "impl-1" (:worker-name taken)))))

  (testing "claim-in-place: move-to same as queue status"
    (let [task (boards/create-task! {:repo-path "/tmp/queue-repo2" :title "Needs plan check"})
          _ (boards/update-task! (:id task) {:status "plan_review"})
          taken (boards/take-task! {:repo-path "/tmp/queue-repo2"
                                    :status "plan_review"
                                    :move-to "plan_review"
                                    :worker-name "checker-1"})]
      (is (= "plan_review" (:status taken)))
      (is (= "checker-1" (:worker-name taken)))))

  (testing "auto-assign skips claimed tasks in the queue"
    (let [t1 (boards/create-task! {:repo-path "/tmp/queue-repo3" :title "Claimed"})
          t2 (boards/create-task! {:repo-path "/tmp/queue-repo3" :title "Free"})
          _ (boards/update-task! (:id t1) {:status "plan_review"})
          _ (boards/update-task! (:id t2) {:status "plan_review"})
          _ (boards/take-task! {:task-id (:id t1) :status "plan_review"
                                :move-to "plan_review" :worker-name "checker-1"})
          taken (boards/take-task! {:repo-path "/tmp/queue-repo3"
                                    :status "plan_review"
                                    :move-to "plan_review"
                                    :worker-name "checker-2"})]
      (is (= (:id t2) (:id taken)))))

  (testing "explicit task-id fails when task is in a different queue"
    (let [task (boards/create-task! {:repo-path "/tmp/queue-repo4" :title "Still pending"})]
      (is (thrown-with-msg? js/Error #"not in queue 'ready'"
                            (boards/take-task! {:task-id (:id task)
                                                :status "ready"
                                                :worker-name "impl-1"})))))

  (testing "explicit task-id fails when task is already claimed"
    (let [task (boards/create-task! {:repo-path "/tmp/queue-repo5" :title "Claim twice"})
          _ (boards/update-task! (:id task) {:status "plan_review"})
          _ (boards/take-task! {:task-id (:id task) :status "plan_review"
                                :move-to "plan_review" :worker-name "checker-1"})]
      (is (thrown-with-msg? js/Error #"already claimed by checker-1"
                            (boards/take-task! {:task-id (:id task)
                                                :status "plan_review"
                                                :move-to "plan_review"
                                                :worker-name "checker-2"})))))

  (testing "rejects a queue status not on the board"
    (boards/create-task! {:repo-path "/tmp/queue-repo6" :title "T"})
    (is (thrown-with-msg? js/Error #"Invalid status 'bogus'"
                          (boards/take-task! {:repo-path "/tmp/queue-repo6"
                                              :status "bogus"
                                              :worker-name "w"}))))

  (testing "rejects a move-to status not on the board"
    (boards/create-task! {:repo-path "/tmp/queue-repo7" :title "T"})
    (is (thrown-with-msg? js/Error #"Invalid status 'bogus'"
                          (boards/take-task! {:repo-path "/tmp/queue-repo7"
                                              :move-to "bogus"
                                              :worker-name "w"}))))

  (testing "empty queue is nil, not an error"
    (boards/get-or-create-board! "/tmp/queue-repo8")
    (is (nil? (boards/take-task! {:repo-path "/tmp/queue-repo8"
                                  :status "ready"
                                  :worker-name "w"}))))

  (testing "blocked tasks are skipped in non-pending queues too"
    (let [dep (boards/create-task! {:repo-path "/tmp/queue-repo9" :title "Dep"})
          t (boards/create-task! {:repo-path "/tmp/queue-repo9" :title "Blocked ready"
                                  :blocked-by [(:id dep)]})
          _ (boards/update-task! (:id t) {:status "ready"})]
      (is (nil? (boards/take-task! {:repo-path "/tmp/queue-repo9"
                                    :status "ready"
                                    :worker-name "w"}))))))

;; ============================================================================
;; Update Task Tests
;; ============================================================================

(deftest update-task-test
  (testing "changes status"
    (let [task (boards/create-task! {:repo-path "/tmp/update-repo"
                                     :title "To update"})
          updated (boards/update-task! (:id task) {:status "in_progress"})]
      (is (= "in_progress" (:status updated)))))

  (testing "changes title"
    (let [task (boards/create-task! {:repo-path "/tmp/update-repo"
                                     :title "Old title"})
          updated (boards/update-task! (:id task) {:title "New title"})]
      (is (= "New title" (:title updated)))))

  (testing "changes description"
    (let [task (boards/create-task! {:repo-path "/tmp/update-repo"
                                     :title "With desc"
                                     :description "Old desc"})
          updated (boards/update-task! (:id task) {:description "New desc"})]
      (is (= "New desc" (:description updated)))))

  (testing "clears description with nil"
    (let [task (boards/create-task! {:repo-path "/tmp/update-repo"
                                     :title "Clear desc"
                                     :description "Has desc"})
          updated (boards/update-task! (:id task) {:description nil})]
      (is (nil? (:description updated)))))

  (testing "validates status against board's allowed statuses"
    (let [task (boards/create-task! {:repo-path "/tmp/update-repo"
                                     :title "Bad status"})]
      (is (thrown-with-msg? js/Error #"Invalid status"
                            (boards/update-task! (:id task) {:status "nonexistent_status"})))))

  (testing "adds note when provided"
    (let [task (boards/create-task! {:repo-path "/tmp/update-repo"
                                     :title "With note"})
          _ (boards/update-task! (:id task) {:status "in_progress"
                                             :note "Status changed"
                                             :author "reviewer"})
          notes (boards/list-notes (:id task))]
      (is (= 1 (count notes)))
      (is (= "Status changed" (:content (first notes))))
      (is (= "reviewer" (:author (first notes))))))

  (testing "sets persist flag"
    (let [task (boards/create-task! {:repo-path "/tmp/update-repo"
                                     :title "Persist me"})
          updated (boards/update-task! (:id task) {:persist true})]
      (is (true? (:persist updated)))))

  (testing "fails on non-existent task"
    (is (thrown-with-msg? js/Error #"not found"
                          (boards/update-task! "no-such-task" {:title "nope"})))))

(deftest update-task-releases-claim-test
  (testing "status change clears the worker"
    (let [task (boards/create-task! {:repo-path "/tmp/release-repo" :title "Phase task"})
          _ (boards/take-task! {:task-id (:id task) :worker-name "planner-1" :worker-id "p-1"})
          updated (boards/update-task! (:id task) {:status "plan_review"})]
      (is (= "plan_review" (:status updated)))
      (is (nil? (:worker-name updated)))
      (is (nil? (:worker-id updated)))))

  (testing "non-status updates keep the worker"
    (let [task (boards/create-task! {:repo-path "/tmp/release-repo" :title "Keep worker"})
          _ (boards/take-task! {:task-id (:id task) :worker-name "planner-1" :worker-id "p-1"})
          updated (boards/update-task! (:id task) {:description "enriched plan"})]
      (is (= "planner-1" (:worker-name updated)))
      (is (= "p-1" (:worker-id updated)))))

  (testing "setting status to its current value keeps the worker"
    (let [task (boards/create-task! {:repo-path "/tmp/release-repo" :title "Same status"})
          _ (boards/take-task! {:task-id (:id task) :worker-name "planner-1" :worker-id "p-1"})
          updated (boards/update-task! (:id task) {:status "in_progress" :note "still at it" :author "planner-1"})]
      (is (= "planner-1" (:worker-name updated))))))

;; ============================================================================
;; List Tasks Tests
;; ============================================================================

(deftest list-tasks-test
  (let [board (boards/get-or-create-board! "/tmp/list-repo")]

    (testing "returns empty list when no tasks"
      (is (= [] (boards/list-tasks (:id board) {}))))

    ;; Create some tasks with different statuses
    (let [t-pending (boards/create-task! {:repo-path "/tmp/list-repo"
                                          :title "Pending task"})
          t-progress (boards/create-task! {:repo-path "/tmp/list-repo"
                                           :title "In progress task"})
          _ (boards/update-task! (:id t-progress) {:status "in_progress"})
          t-done (boards/create-task! {:repo-path "/tmp/list-repo"
                                       :title "Done task"})
          _ (boards/update-task! (:id t-done) {:status "done"})
          t-rejected (boards/create-task! {:repo-path "/tmp/list-repo"
                                           :title "Rejected task"})
          _ (boards/update-task! (:id t-rejected) {:status "rejected"})]

      (testing "hides done+rejected by default"
        (let [tasks (boards/list-tasks (:id board) {})]
          (is (= 2 (count tasks)))
          (is (every? #(not (#{"done" "rejected"} (:status %))) tasks))))

      (testing "shows done+rejected when show-done is true"
        (let [tasks (boards/list-tasks (:id board) {:show-done true})]
          (is (= 4 (count tasks)))))

      (testing "filters by status vector"
        (let [tasks (boards/list-tasks (:id board) {:status ["pending"]})]
          (is (= 1 (count tasks)))
          (is (= "pending" (:status (first tasks))))))

      (testing "filters by multiple statuses"
        (let [tasks (boards/list-tasks (:id board) {:status ["pending" "in_progress"]})]
          (is (= 2 (count tasks)))))

      (testing "filters by worker-id"
        (boards/take-task! {:task-id (:id t-pending)
                            :worker-name "worker-a"
                            :worker-id "wid-a"})
        (let [tasks (boards/list-tasks (:id board) {:worker-id "wid-a" :show-done true})]
          (is (= 1 (count tasks)))
          (is (= "wid-a" (:worker-id (first tasks))))))

      (testing "includes notes when requested"
        (boards/add-note! {:task-id (:id t-progress)
                           :author "user"
                           :content "A note"})
        ;; t-pending was taken above so there are now 2 in_progress tasks
        (let [tasks (boards/list-tasks (:id board) {:status ["in_progress"]
                                                    :include-notes true})
              task-with-note (first (filter #(= (:id t-progress) (:id %)) tasks))]
          (is (= 2 (count tasks)))
          (is (every? #(vector? (:notes %)) tasks))
          (is (= 1 (count (:notes task-with-note)))))))))

;; ============================================================================
;; Note Tests
;; ============================================================================

(deftest add-note-test
  (testing "creates a note"
    (let [task (boards/create-task! {:repo-path "/tmp/note-repo"
                                     :title "Task for notes"})
          note (boards/add-note! {:task-id (:id task)
                                  :author "commenter"
                                  :content "This is a note"})]
      (is (string? (:id note)))
      (is (= (:id task) (:task-id note)))
      (is (= "commenter" (:author note)))
      (is (= "This is a note" (:content note)))
      (is (string? (:created-at note)))))

  (testing "updates task timestamp"
    (let [task (boards/create-task! {:repo-path "/tmp/note-repo"
                                     :title "Timestamp task"})
          original-task (boards/get-task (:id task))
          _ (boards/add-note! {:task-id (:id task)
                               :author "user"
                               :content "Updates timestamp"})
          updated-task (boards/get-task (:id task))]
      (is (>= (compare (:updated-at updated-task) (:updated-at original-task)) 0))))

  (testing "updates board timestamp"
    (let [board (boards/get-or-create-board! "/tmp/note-board-ts")
          task (boards/create-task! {:repo-path "/tmp/note-board-ts"
                                     :title "Board timestamp task"})
          original-board (boards/get-board (:id board))
          _ (boards/add-note! {:task-id (:id task)
                               :author "user"
                               :content "Updates board timestamp"})
          updated-board (boards/get-board (:id board))]
      (is (>= (compare (:updated-at updated-board) (:updated-at original-board)) 0))))

  (testing "fails on non-existent task"
    (is (thrown-with-msg? js/Error #"not found"
                          (boards/add-note! {:task-id "no-such-task"
                                             :author "user"
                                             :content "orphan note"})))))

(deftest list-notes-test
  (testing "returns empty list when no notes"
    (let [task (boards/create-task! {:repo-path "/tmp/empty-notes"
                                     :title "No notes"})]
      (is (= [] (boards/list-notes (:id task))))))

  (testing "returns notes in creation order"
    (let [task (boards/create-task! {:repo-path "/tmp/ordered-notes"
                                     :title "With notes"})
          _ (boards/add-note! {:task-id (:id task) :author "a" :content "First"})
          _ (boards/add-note! {:task-id (:id task) :author "b" :content "Second"})
          _ (boards/add-note! {:task-id (:id task) :author "c" :content "Third"})
          notes (boards/list-notes (:id task))]
      (is (= 3 (count notes)))
      (is (= "First" (:content (first notes))))
      (is (= "Third" (:content (last notes)))))))

;; ============================================================================
;; Task Dependency Tests
;; ============================================================================

(deftest task-dependencies-test
  (testing "task with unresolved dependency shows as blocked"
    (let [t1 (boards/create-task! {:repo-path "/tmp/dep-repo" :title "Blocking task"})
          t2 (boards/create-task! {:repo-path "/tmp/dep-repo" :title "Blocked task"
                                   :blocked-by [(:id t1)]})]
      (is (= "blocked" (:status t2)))
      (is (= [(:id t1)] (:blocked-by t2)))))

  (testing "task unblocks when dependency completes"
    (let [t1 (boards/create-task! {:repo-path "/tmp/dep-repo2" :title "Will complete"})
          t2 (boards/create-task! {:repo-path "/tmp/dep-repo2" :title "Waiting"
                                   :blocked-by [(:id t1)]})]
      (is (= "blocked" (:status t2)))
      (boards/update-task! (:id t1) {:status "done"})
      (let [t2-after (boards/get-task (:id t2))]
        (is (= "pending" (:status t2-after)))
        (is (= [] (:blocked-by t2-after))))))

  (testing "take-task fails on blocked task"
    (let [t1 (boards/create-task! {:repo-path "/tmp/dep-repo3" :title "Blocker"})
          t2 (boards/create-task! {:repo-path "/tmp/dep-repo3" :title "Blocked"
                                   :blocked-by [(:id t1)]})]
      (is (thrown-with-msg? js/Error #"blocked"
                            (boards/take-task! {:task-id (:id t2)
                                                :worker-name "agent"
                                                :worker-id "w"})))))

  (testing "update-task can change dependencies"
    (let [t1 (boards/create-task! {:repo-path "/tmp/dep-repo4" :title "Dep 1"})
          t2 (boards/create-task! {:repo-path "/tmp/dep-repo4" :title "Dep 2"})
          t3 (boards/create-task! {:repo-path "/tmp/dep-repo4" :title "Main"
                                   :blocked-by [(:id t1)]})]
      (is (= [(:id t1)] (:blocked-by t3)))
      (boards/update-task! (:id t3) {:blocked-by [(:id t2)]})
      (let [t3-after (boards/get-task (:id t3))]
        (is (= [(:id t2)] (:blocked-by t3-after))))))

  (testing "list-tasks shows effective status"
    (let [board (boards/get-or-create-board! "/tmp/dep-list-repo")
          t1 (boards/create-task! {:repo-path "/tmp/dep-list-repo" :title "Blocker"})
          t2 (boards/create-task! {:repo-path "/tmp/dep-list-repo" :title "Blocked"
                                   :blocked-by [(:id t1)]})
          tasks (boards/list-tasks (:id board) {})]
      ;; t2 should show as blocked
      (let [blocked-task (first (filter #(= (:id t2) (:id %)) tasks))]
        (is (= "blocked" (:status blocked-task))))))

  (testing "task without dependencies has empty blocked-by"
    (let [t1 (boards/create-task! {:repo-path "/tmp/dep-repo5" :title "Independent task"})]
      (is (= "pending" (:status t1)))
      (is (= [] (:blocked-by t1)))))

  (testing "multiple dependencies all must be done to unblock"
    (let [t1 (boards/create-task! {:repo-path "/tmp/dep-repo6" :title "Dep A"})
          t2 (boards/create-task! {:repo-path "/tmp/dep-repo6" :title "Dep B"})
          t3 (boards/create-task! {:repo-path "/tmp/dep-repo6" :title "Blocked by both"
                                   :blocked-by [(:id t1) (:id t2)]})]
      (is (= "blocked" (:status t3)))
      ;; Complete one dep — still blocked
      (boards/update-task! (:id t1) {:status "done"})
      (let [t3-mid (boards/get-task (:id t3))]
        (is (= "blocked" (:status t3-mid)))
        (is (= [(:id t2)] (:blocked-by t3-mid))))
      ;; Complete second dep — unblocked
      (boards/update-task! (:id t2) {:status "done"})
      (let [t3-after (boards/get-task (:id t3))]
        (is (= "pending" (:status t3-after)))
        (is (= [] (:blocked-by t3-after)))))))

;; ============================================================================
;; Board Summary Tests
;; ============================================================================

(deftest board-summary-test
  (testing "returns nil for non-existent board"
    (is (nil? (boards/board-summary "no-such-board"))))

  (testing "returns correct counts per status"
    (let [board (boards/get-or-create-board! "/tmp/summary-repo")
          _ (boards/create-task! {:repo-path "/tmp/summary-repo" :title "P1"})
          _ (boards/create-task! {:repo-path "/tmp/summary-repo" :title "P2"})
          t3 (boards/create-task! {:repo-path "/tmp/summary-repo" :title "IP1"})
          _ (boards/update-task! (:id t3) {:status "in_progress"})
          t4 (boards/create-task! {:repo-path "/tmp/summary-repo" :title "D1"})
          _ (boards/update-task! (:id t4) {:status "done"})
          summary (boards/board-summary (:id board))]
      (is (= (:id board) (:id summary)))
      (is (= "/tmp/summary-repo" (:repo-path summary)))
      (is (= 2 (get (:task-counts summary) "pending")))
      (is (= 1 (get (:task-counts summary) "in_progress")))
      (is (= 1 (get (:task-counts summary) "done"))))))

(deftest list-boards-with-summary-test
  (testing "returns empty list when no boards"
    (is (= [] (boards/list-boards-with-summary))))

  (testing "returns all boards with task counts"
    (let [_ (boards/create-task! {:repo-path "/tmp/sum-repo-1" :title "T1"})
          _ (boards/create-task! {:repo-path "/tmp/sum-repo-1" :title "T2"})
          _ (boards/create-task! {:repo-path "/tmp/sum-repo-2" :title "T3"})
          summaries (boards/list-boards-with-summary)]
      (is (= 2 (count summaries)))
      (is (every? #(contains? % :task-counts) summaries))
      ;; Each board should have its own counts
      (let [repo1 (first (filter #(= "/tmp/sum-repo-1" (:repo-path %)) summaries))
            repo2 (first (filter #(= "/tmp/sum-repo-2" (:repo-path %)) summaries))]
        (is (= 2 (get (:task-counts repo1) "pending")))
        (is (= 1 (get (:task-counts repo2) "pending")))))))

;; ============================================================================
;; Dependency graph traversal tests (get-upstream / get-downstream)
;; ============================================================================
;;
;; Test graph. Arrow A --> B means "A depends on B" (A is blocked by B):
;;
;;   D --> B --> A
;;         ^
;;         |
;;   E --> C --> A
;;
;; So for A: upstream = [], downstream = [B, C, D, E]
;; For B: upstream = [A], downstream = [D]
;; For D: upstream = [B, A], downstream = []

(defn- build-diamond-graph [repo]
  (let [a (boards/create-task! {:repo-path repo :title "A"})
        b (boards/create-task! {:repo-path repo :title "B" :blocked-by [(:id a)]})
        c (boards/create-task! {:repo-path repo :title "C" :blocked-by [(:id a)]})
        d (boards/create-task! {:repo-path repo :title "D" :blocked-by [(:id b)]})
        e (boards/create-task! {:repo-path repo :title "E" :blocked-by [(:id c)]})]
    {:a a :b b :c c :d d :e e}))

(deftest get-upstream-empty-cases-test
  (testing "returns [] for unknown task id"
    (is (= [] (boards/get-upstream "does-not-exist" {}))))

  (testing "returns [] for task with no dependencies"
    (let [t (boards/create-task! {:repo-path "/tmp/up-empty" :title "Standalone"})]
      (is (= [] (boards/get-upstream (:id t) {}))))))

(deftest get-upstream-transitive-test
  (testing "returns all transitive ancestors in BFS order"
    (let [{:keys [a b d]} (build-diamond-graph "/tmp/up-trans")
          result (boards/get-upstream (:id d) {})
          ids (mapv :id result)]
      (is (= 2 (count result)))
      ;; BFS: B at depth 1 first, then A at depth 2
      (is (= (:id b) (first ids)))
      (is (= (:id a) (second ids)))
      (is (= 1 (:depth (first result))))
      (is (= 2 (:depth (second result)))))))

(deftest get-upstream-depth-limit-test
  (testing "depth=1 returns only direct dependencies"
    (let [{:keys [a b d]} (build-diamond-graph "/tmp/up-d1")
          result (boards/get-upstream (:id d) {:depth 1})]
      (is (= 1 (count result)))
      (is (= (:id b) (:id (first result))))
      (is (not (some #(= (:id a) (:id %)) result)))))

  (testing "depth=0 returns empty"
    (let [{:keys [d]} (build-diamond-graph "/tmp/up-d0")]
      (is (= [] (boards/get-upstream (:id d) {:depth 0}))))))

(deftest get-downstream-transitive-test
  (testing "returns all transitive descendants, converging paths deduped"
    (let [{:keys [a b c d e]} (build-diamond-graph "/tmp/down-trans")
          result (boards/get-downstream (:id a) {})
          ids (set (map :id result))]
      ;; B and C at depth 1, D and E at depth 2 — all unique, 4 total
      (is (= 4 (count result)))
      (is (= #{(:id b) (:id c) (:id d) (:id e)} ids))
      (let [depth-by-id (into {} (map (juxt :id :depth) result))]
        (is (= 1 (depth-by-id (:id b))))
        (is (= 1 (depth-by-id (:id c))))
        (is (= 2 (depth-by-id (:id d))))
        (is (= 2 (depth-by-id (:id e))))))))

(deftest get-downstream-depth-limit-test
  (testing "depth=1 returns only directly-blocked tasks"
    (let [{:keys [a b c]} (build-diamond-graph "/tmp/down-d1")
          result (boards/get-downstream (:id a) {:depth 1})
          ids (set (map :id result))]
      (is (= 2 (count result)))
      (is (= #{(:id b) (:id c)} ids)))))

(deftest dep-graph-cycle-safety-test
  (testing "cycles do not cause infinite loops"
    ;; Create X and Y, then make them depend on each other (2-cycle).
    ;; After the fix: start-id IS tracked through cycles, so upstream of X
    ;; returns [Y@1, X@2]. `(some #{X} ids)` is true -> cycle detected.
    (let [x (boards/create-task! {:repo-path "/tmp/cycle" :title "X"})
          y (boards/create-task! {:repo-path "/tmp/cycle" :title "Y" :blocked-by [(:id x)]})]
      (boards/update-task! (:id x) {:blocked-by [(:id y)]})
      ;; Upstream of X: Y at depth 1, then X rediscovered at depth 2 via cycle.
      (let [up (boards/get-upstream (:id x) {})]
        (is (= 2 (count up)))
        (is (= {:id (:id y) :depth 1} (select-keys (first up) [:id :depth])))
        (is (= {:id (:id x) :depth 2} (select-keys (second up) [:id :depth]))))
      ;; Downstream of X: same topology by symmetry.
      (let [down (boards/get-downstream (:id x) {})]
        (is (= 2 (count down)))
        (is (= {:id (:id y) :depth 1} (select-keys (first down) [:id :depth])))
        (is (= {:id (:id x) :depth 2} (select-keys (second down) [:id :depth])))))))

(deftest dep-graph-self-cycle-test
  (testing "self-loop (X blocked by X) surfaces X in its own ancestors at depth 1"
    (let [x (boards/create-task! {:repo-path "/tmp/self-cycle" :title "X"})]
      (boards/update-task! (:id x) {:blocked-by [(:id x)]})
      (let [up (boards/get-upstream (:id x) {})]
        (is (= 1 (count up)))
        (is (= {:id (:id x) :depth 1} (select-keys (first up) [:id :depth]))))
      (let [down (boards/get-downstream (:id x) {})]
        (is (= 1 (count down)))
        (is (= {:id (:id x) :depth 1} (select-keys (first down) [:id :depth]))))))

  (testing "standalone task (no deps) still returns [] — no self-entry without a cycle"
    (let [t (boards/create-task! {:repo-path "/tmp/standalone" :title "Standalone"})]
      (is (= [] (boards/get-upstream (:id t) {})))
      (is (= [] (boards/get-downstream (:id t) {}))))))

(deftest dep-graph-depth-2-on-3-chain-test
  (testing "depth=2 on a 3-chain returns both ancestors with correct depths"
    ;; A <- B <- C <- D  (A has no deps; B depends on A; C on B; D on C)
    (let [a (boards/create-task! {:repo-path "/tmp/chain3" :title "A"})
          b (boards/create-task! {:repo-path "/tmp/chain3" :title "B" :blocked-by [(:id a)]})
          c (boards/create-task! {:repo-path "/tmp/chain3" :title "C" :blocked-by [(:id b)]})
          d (boards/create-task! {:repo-path "/tmp/chain3" :title "D" :blocked-by [(:id c)]})
          result (boards/get-upstream (:id d) {:depth 2})]
      (is (= 2 (count result)))
      (is (= (:id c) (:id (first result))))
      (is (= 1 (:depth (first result))))
      (is (= (:id b) (:id (second result))))
      (is (= 2 (:depth (second result))))
      ;; A is at depth 3 and should be cut off
      (is (not (some #(= (:id a) (:id %)) result))))))

(deftest dep-graph-negative-depth-test
  (testing "negative depth throws; ex-data carries :invalid-depth for logging"
    (let [t (boards/create-task! {:repo-path "/tmp/neg-depth" :title "T"})]
      (is (thrown-with-msg? js/Error #"depth must be a non-negative integer"
                            (boards/get-upstream (:id t) {:depth -1})))
      (is (thrown-with-msg? js/Error #"depth must be a non-negative integer"
                            (boards/get-downstream (:id t) {:depth -3})))
      ;; ex-data carries the offending value; the MCP tools/call path
      ;; surfaces the ex-message as an MCP tool error (isError: true).
      (let [ed (try (boards/get-upstream (:id t) {:depth -1}) nil
                    (catch :default e (ex-data e)))]
        (is (= -1 (:invalid-depth ed)))))))

(deftest dep-graph-empty-fields-test
  (testing "empty :fields [] falls back to defaults (title, status, blocked-by)"
    (let [a (boards/create-task! {:repo-path "/tmp/empty-fields" :title "A"})
          b (boards/create-task! {:repo-path "/tmp/empty-fields" :title "B" :blocked-by [(:id a)]})
          [entry] (boards/get-upstream (:id b) {:fields []})]
      (is (= (:id a) (:id entry)))
      (is (= "A" (:title entry)))
      (is (contains? entry :status))
      (is (contains? entry :blocked-by))
      ;; Non-default fields absent
      (is (not (contains? entry :description)))
      (is (not (contains? entry :worker-name))))))

(deftest dep-graph-convergent-paths-deduped-test
  (testing "a node reachable via two paths from the start appears once, at the
            hop where it was first discovered"
    ;; A depends on both B and C directly; B also depends on C. So from A,
    ;; C is reachable via two paths (A->C direct, and A->B->C). BFS
    ;; enumerates A's full frontier at hop 1 (both B and C) before recursing,
    ;; so C is recorded at hop 1 and the `(remove visited)` step on the
    ;; hop-2 frontier drops the A->B->C rediscovery. This tests the
    ;; visited-set dedup, not any "pick the shorter path" logic — depth is
    ;; per-hop rather than per-node, so whichever path wins the race is the
    ;; one that survives.
    (let [a (boards/create-task! {:repo-path "/tmp/converge" :title "A"})
          c (boards/create-task! {:repo-path "/tmp/converge" :title "C"})
          b (boards/create-task! {:repo-path "/tmp/converge" :title "B" :blocked-by [(:id c)]})]
      (boards/update-task! (:id a) {:blocked-by [(:id b) (:id c)]})
      (let [result (boards/get-upstream (:id a) {})
            depth-by-id (into {} (map (juxt :id :depth) result))]
        ;; C appears exactly once, not twice
        (is (= 2 (count result)))
        (is (= 1 (get depth-by-id (:id b))))
        (is (= 1 (get depth-by-id (:id c))))))))

(deftest dep-graph-dangling-dependency-row-test
  (testing "a task_dependencies row pointing to a nonexistent task is skipped"
    ;; Create A, then insert a dep row pointing at a ghost task ID. The schema
    ;; enforces FK, so we temporarily disable foreign_keys for the insert —
    ;; mimicking the degenerate state that could arise from an external DB
    ;; corruption or a future migration bug. The traversal should degrade
    ;; gracefully (fetch-enriched-tasks-by-ids returns {} for the ghost,
    ;; the `keep` filter drops it).
    (let [a (boards/create-task! {:repo-path "/tmp/dangling" :title "A"})
          ^js db-inst (db/db)]
      (.exec db-inst "PRAGMA foreign_keys = OFF")
      (try
        (let [^js ins-stmt (.prepare db-inst
                                     "INSERT INTO task_dependencies (task_id, depends_on_task_id) VALUES (?, ?)")]
          (.run ins-stmt (:id a) "ghost-task-id"))
        (finally
          (.exec db-inst "PRAGMA foreign_keys = ON")))
      ;; Traversal should not crash and should return [] (ghost-id exists
      ;; in edges but not in tasks table).
      (is (= [] (boards/get-upstream (:id a) {}))))))

(deftest dep-graph-default-fields-test
  (testing "default fields include title, status, blocked-by, plus id and depth"
    (let [{:keys [a b]} (build-diamond-graph "/tmp/fields-default")
          [entry] (boards/get-upstream (:id b) {})]
      (is (= (:id a) (:id entry)))
      (is (= "A" (:title entry)))
      (is (contains? entry :status))
      (is (contains? entry :blocked-by))
      (is (= 1 (:depth entry)))
      ;; Non-default fields should be absent
      (is (not (contains? entry :description)))
      (is (not (contains? entry :worker-name))))))

(deftest dep-graph-custom-fields-test
  (testing "custom fields narrow the projection; id and depth always included"
    (let [{:keys [b d]} (build-diamond-graph "/tmp/fields-custom")
          [entry] (boards/get-upstream (:id d) {:fields [:title] :depth 1})]
      (is (= (:id b) (:id entry)))
      (is (= "B" (:title entry)))
      (is (= 1 (:depth entry)))
      (is (not (contains? entry :status)))
      (is (not (contains? entry :blocked-by))))))

(deftest dep-graph-invalid-fields-test
  (testing "unknown field names throw"
    (let [{:keys [d]} (build-diamond-graph "/tmp/fields-bad")]
      (is (thrown-with-msg? js/Error #"Unknown fields"
                            (boards/get-upstream (:id d) {:fields [:title :bogus]})))))
  (testing "error message and :allowed ex-data echo snake_case names that
            match what the MCP schema advertises — not the internal
            kebab-case form"
    (let [{:keys [d]} (build-diamond-graph "/tmp/fields-snake")]
      (try
        (boards/get-upstream (:id d) {:fields [:title :blocked-by :bogus-thing]})
        (is false "should have thrown")
        (catch js/Error e
          (let [msg (.-message e)
                ed  (ex-data e)]
            (is (re-find #"blocked_by" msg))
            (is (re-find #"board_id" msg))
            (is (not (re-find #"blocked-by" msg)))
            (is (contains? (set (:allowed ed)) "blocked_by"))
            (is (not (contains? (set (:allowed ed)) "blocked-by")))))))))

(deftest dep-graph-status-reflects-blocked-test
  (testing "returned status uses the effective (blocked) status"
    (let [{:keys [a b d]} (build-diamond-graph "/tmp/status-eff")
          result (boards/get-downstream (:id a) {})
          b-entry (first (filter #(= (:id b) (:id %)) result))
          d-entry (first (filter #(= (:id d) (:id %)) result))]
      ;; B is blocked by A (pending), so B shows as "blocked"
      (is (= "blocked" (:status b-entry)))
      ;; D is blocked by B, so D also shows as "blocked"
      (is (= "blocked" (:status d-entry))))))

;; ============================================================================
;; Priority & Tags
;; ============================================================================

(deftest create-task-priority-and-tags-defaults-test
  (let [task (boards/create-task! {:repo-path "/tmp/pt-defaults" :title "Plain"})]
    (is (= 0 (:priority task)))
    (is (= [] (:tags task)))))

(deftest create-task-priority-and-tags-test
  (let [task (boards/create-task! {:repo-path "/tmp/pt-create" :title "Tagged"
                                   :priority 5
                                   :tags ["Security" " bug " "security" ""]})]
    (is (= 5 (:priority task)))
    (testing "tags are trimmed, lowercased, deduped, blank-dropped and sorted"
      (is (= ["bug" "security"] (:tags task))))
    (testing "get-task returns the same tags"
      (is (= ["bug" "security"] (:tags (boards/get-task (:id task))))))))

(deftest create-task-unknown-board-test
  (testing "a key that is not an absolute path does not create a board"
    (let [board (boards/get-or-create-board! "/tmp/known-board")]
      (doseq [bad [(:id board) "relative/repo" ""]]
        (is (thrown-with-msg? js/Error #"No board found for repo"
                              (boards/create-task! {:repo-path bad :title "t"}))))
      (is (= [(:id board)] (mapv :id (boards/list-boards))))))

  (testing "an existing board is used whatever its key"
    (let [board (boards/get-or-create-board! "legacy-key")
          task (boards/create-task! {:repo-path "legacy-key" :title "t"})]
      (is (= (:id board) (:board-id task))))))

(deftest create-task-rejects-non-integer-priority-test
  (doseq [bad ["high" 1.5 true]]
    (is (thrown-with-msg? js/Error #"priority must be an integer"
                          (boards/create-task! {:repo-path "/tmp/pt-bad" :title "Bad"
                                                :priority bad})))))

(deftest update-task-priority-and-tags-test
  (let [task (boards/create-task! {:repo-path "/tmp/pt-update" :title "T"
                                   :priority 1 :tags ["a" "b"]})]
    (testing "omitting priority and tags leaves them untouched"
      (let [updated (boards/update-task! (:id task) {:title "T2"})]
        (is (= 1 (:priority updated)))
        (is (= ["a" "b"] (:tags updated)))))
    (testing "setting priority and replacing tags"
      (let [updated (boards/update-task! (:id task) {:priority -3 :tags ["c"]})]
        (is (= -3 (:priority updated)))
        (is (= ["c"] (:tags updated)))))
    (testing "empty tags clears them"
      (is (= [] (:tags (boards/update-task! (:id task) {:tags []})))))
    (testing "invalid priority throws"
      (is (thrown-with-msg? js/Error #"priority must be an integer"
                            (boards/update-task! (:id task) {:priority "urgent"}))))))

(deftest take-task-prefers-highest-priority-test
  (let [repo "/tmp/pt-take"
        low (boards/create-task! {:repo-path repo :title "low" :priority -1})
        mid-old (boards/create-task! {:repo-path repo :title "mid-old"})
        high (boards/create-task! {:repo-path repo :title "high" :priority 10})
        take! #(boards/take-task! {:repo-path repo :worker-name "w"})]
    (is (= (:id high) (:id (take!))))
    (is (= (:id mid-old) (:id (take!))))
    (is (= (:id low) (:id (take!))))))

(deftest take-task-filters-by-tags-test
  (let [repo "/tmp/pt-take-tags"
        _untagged (boards/create-task! {:repo-path repo :title "untagged" :priority 100})
        ui (boards/create-task! {:repo-path repo :title "ui" :tags ["frontend"]})
        sec (boards/create-task! {:repo-path repo :title "sec" :tags ["security"] :priority 2})]
    (testing "takes the highest-priority task having any of the tags"
      (is (= (:id sec) (:id (boards/take-task! {:repo-path repo :worker-name "w"
                                                 :tags ["security" "frontend"]})))))
    (testing "tag matching is case-insensitive"
      (is (= (:id ui) (:id (boards/take-task! {:repo-path repo :worker-name "w"
                                                :tags ["FrontEnd"]})))))
    (testing "nil when no task matches the tags"
      (is (nil? (boards/take-task! {:repo-path repo :worker-name "w"
                                    :tags ["security"]}))))))

(deftest list-tasks-priority-order-and-tag-filter-test
  (let [repo "/tmp/pt-list"
        board (boards/get-or-create-board! repo)
        a (boards/create-task! {:repo-path repo :title "a" :tags ["x"]})
        b (boards/create-task! {:repo-path repo :title "b" :priority 3 :tags ["y"]})
        c (boards/create-task! {:repo-path repo :title "c" :tags ["x" "z"]})]
    (testing "ordered by priority desc, then oldest first"
      (is (= (mapv :id [b a c]) (mapv :id (boards/list-tasks (:id board) {})))))
    (testing "tags filter matches any of the given tags"
      (is (= (mapv :id [a c]) (mapv :id (boards/list-tasks (:id board) {:tags ["x"]}))))
      (is (= (mapv :id [b c]) (mapv :id (boards/list-tasks (:id board) {:tags ["y" "Z"]})))))
    (testing "every listed task carries its tags"
      (is (= [["y"] ["x"] ["x" "z"]] (mapv :tags (boards/list-tasks (:id board) {})))))))

(deftest dep-graph-priority-and-tags-fields-test
  (let [repo "/tmp/pt-graph"
        a (boards/create-task! {:repo-path repo :title "A" :priority 4 :tags ["t"]})
        b (boards/create-task! {:repo-path repo :title "B" :blocked-by [(:id a)]})
        [entry] (boards/get-upstream (:id b) {:fields [:priority :tags]})]
    (is (= 4 (:priority entry)))
    (is (= ["t"] (:tags entry)))))

(deftest update-task-allowed-keys-include-priority-and-tags-test
  (is (contains? boards/update-task-allowed-keys :priority))
  (is (contains? boards/update-task-allowed-keys :tags)))

;; ============================================================================
;; Assignee (optional pre-assignment of a task to a named agent)
;; ============================================================================

(deftest create-task-assignee-test
  (testing "defaults to nil"
    (is (nil? (:assignee (boards/create-task! {:repo-path "/tmp/as-create" :title "t"})))))
  (testing "is stored when given"
    (is (= "alice" (:assignee (boards/create-task! {:repo-path "/tmp/as-create" :title "t"
                                                    :assignee "alice"})))))
  (testing "blank assignee is stored as nil"
    (is (nil? (:assignee (boards/create-task! {:repo-path "/tmp/as-create" :title "t"
                                               :assignee "  "}))))))

(deftest update-task-assignee-test
  (let [task (boards/create-task! {:repo-path "/tmp/as-update" :title "t"})]
    (testing "sets the assignee"
      (is (= "bob" (:assignee (boards/update-task! (:id task) {:assignee "bob"})))))
    (testing "omitting assignee leaves it unchanged"
      (is (= "bob" (:assignee (boards/update-task! (:id task) {:title "renamed"})))))
    (testing "unclaimed status change (human drag, column removal) keeps the assignee"
      (is (= "bob" (:assignee (boards/update-task! (:id task) {:status "ready"})))))
    (testing "status change by the claiming assignee clears it, so the next phase is claimable by anyone"
      (boards/take-task! {:task-id (:id task) :worker-name "bob" :status "ready"})
      (is (nil? (:assignee (boards/update-task! (:id task) {:status "testing"})))))
    (testing "an assignee given with the status change is kept"
      (is (= "carol" (:assignee (boards/update-task! (:id task) {:status "in_review" :assignee "carol"})))))
    (testing "nil clears it"
      (is (nil? (:assignee (boards/update-task! (:id task) {:assignee nil})))))
    (testing "blank clears it"
      (boards/update-task! (:id task) {:assignee "bob"})
      (is (nil? (:assignee (boards/update-task! (:id task) {:assignee ""})))))))

(deftest take-task-respects-assignee-test
  (let [repo "/tmp/as-take"
        for-alice (boards/create-task! {:repo-path repo :title "alice's" :priority 5
                                        :assignee "alice"})
        open (boards/create-task! {:repo-path repo :title "open"})]
    (testing "auto-assign skips tasks assigned to someone else"
      (is (= (:id open) (:id (boards/take-task! {:repo-path repo :worker-name "bob"})))))
    (testing "explicit claim of another agent's task is refused"
      (is (thrown-with-msg? js/Error #"assigned to alice"
                            (boards/take-task! {:task-id (:id for-alice) :worker-name "bob"}))))
    (testing "the assignee auto-assigns their own task"
      (is (= (:id for-alice) (:id (boards/take-task! {:repo-path repo :worker-name "alice"})))))))

(deftest list-tasks-assignee-filter-test
  (let [repo "/tmp/as-list"
        board (boards/get-or-create-board! repo)
        a (boards/create-task! {:repo-path repo :title "a" :assignee "alice"})
        _b (boards/create-task! {:repo-path repo :title "b"})]
    (is (= [(:id a)] (mapv :id (boards/list-tasks (:id board) {:assignee "alice"}))))))

(deftest assignee-is-an-allowed-update-and-graph-field-test
  (is (contains? boards/update-task-allowed-keys :assignee))
  (is (contains? boards/dep-graph-fields :assignee)))

(deftest new-statuses-are-valid-test
  (let [task (boards/create-task! {:repo-path "/tmp/new-statuses" :title "t"})]
    (is (= "needs_owner" (:status (boards/update-task! (:id task) {:status "needs_owner"}))))
    (is (= "testing" (:status (boards/update-task! (:id task) {:status "testing"}))))))

;; ============================================================================
;; Task ID prefix resolution
;; ============================================================================

(defn- insert-task-with-id!
  "Insert a task with a chosen id (create-task! always generates a UUID)."
  [repo id title]
  (let [board (boards/get-or-create-board! repo)]
    (.run (.prepare (db/db) "INSERT INTO tasks (id, board_id, title) VALUES (?, ?, ?)")
          id (:id board) title)
    id))

(deftest resolve-task-id-test
  (let [repo "/tmp/prefix-resolve"
        task (boards/create-task! {:repo-path repo :title "t"})
        id (:id task)]
    (testing "exact id resolves to itself"
      (is (= id (boards/resolve-task-id id))))
    (testing "a unique prefix resolves to the full id"
      (is (= id (boards/resolve-task-id (subs id 0 8)))))
    (testing "unknown id throws Task not found"
      (is (thrown-with-msg? js/Error #"Task not found: zzzz"
                            (boards/resolve-task-id "zzzz"))))
    (testing "blank id throws Task not found"
      (is (thrown-with-msg? js/Error #"Task not found"
                            (boards/resolve-task-id ""))))
    (testing "LIKE wildcards are matched literally"
      (is (thrown-with-msg? js/Error #"Task not found"
                            (boards/resolve-task-id "%"))))))

(deftest resolve-task-id-exact-match-wins-test
  (let [repo "/tmp/prefix-exact"
        short-id (insert-task-with-id! repo "abc" "short")
        _long-id (insert-task-with-id! repo "abcdef" "long")]
    (is (= short-id (boards/resolve-task-id "abc")))))

(deftest resolve-task-id-ambiguous-test
  (let [repo "/tmp/prefix-ambiguous"]
    (insert-task-with-id! repo "dup-1" "First dup")
    (insert-task-with-id! repo "dup-2" "Second dup")
    (is (thrown-with-msg? js/Error #"(?s)ambiguous.*dup-1.*First dup.*dup-2.*Second dup"
                          (boards/resolve-task-id "dup")))))

(deftest resolve-task-id-ambiguous-caps-candidates-test
  (let [repo "/tmp/prefix-many"]
    (doseq [i (range 8)]
      (insert-task-with-id! repo (str "many-" i) (str "Task " i)))
    (is (thrown-with-msg? js/Error #"(?s)8 tasks.*many-4.*and 3 more"
                          (boards/resolve-task-id "many")))
    (is (not (re-find #"many-5"
                      (try (boards/resolve-task-id "many")
                           (catch :default e (ex-message e))))))))

(deftest prefix-ids-accepted-everywhere-test
  (let [repo "/tmp/prefix-everywhere"
        dep (boards/create-task! {:repo-path repo :title "dep"})
        dep-prefix (subs (:id dep) 0 8)
        task (boards/create-task! {:repo-path repo :title "t" :blocked-by [dep-prefix]})
        id (:id task)
        prefix (subs id 0 8)]
    (testing "create-task! resolves :blocked-by prefixes"
      (is (= [(:id dep)] (:blocked-by task))))
    (testing "get-task accepts a prefix and returns the full id"
      (is (= id (:id (boards/get-task prefix)))))
    (testing "get-task returns nil for unknown ids"
      (is (nil? (boards/get-task "no-such-task"))))
    (testing "get-upstream / get-downstream accept prefixes"
      (is (= [(:id dep)] (mapv :id (boards/get-upstream prefix {}))))
      (is (= [id] (mapv :id (boards/get-downstream dep-prefix {})))))
    (testing "get-upstream still returns [] for unknown ids"
      (is (= [] (boards/get-upstream "no-such-task" {}))))
    (testing "add-note! accepts a prefix and stores the full id"
      (is (= id (:task-id (boards/add-note! {:task-id prefix :author "a" :content "hi"})))))
    (testing "list-notes accepts a prefix"
      (is (= ["hi"] (mapv :content (boards/list-notes prefix)))))
    (testing "update-task! accepts a prefix and resolves :blocked-by prefixes"
      (let [updated (boards/update-task! prefix {:title "renamed" :blocked-by [dep-prefix]})]
        (is (= id (:id updated)))
        (is (= "renamed" (:title updated)))
        (is (= [(:id dep)] (boards/get-task-dependencies id)))))
    (testing "update-task! :blocked-by with an unknown id throws Task not found"
      (is (thrown-with-msg? js/Error #"Task not found: nope"
                            (boards/update-task! prefix {:blocked-by ["nope"]}))))
    (testing "take-task! accepts a prefix"
      (boards/update-task! (:id dep) {:status "done"})
      (is (= id (:id (boards/take-task! {:task-id prefix :worker-name "w"})))))
    (testing "update-task! with an ambiguous prefix throws"
      (insert-task-with-id! repo "amb-1" "x")
      (insert-task-with-id! repo "amb-2" "y")
      (is (thrown-with-msg? js/Error #"ambiguous"
                            (boards/update-task! "amb" {:title "z"}))))))

;; ============================================================================
;; list-tasks filters + query-tasks (projection / limit / total)
;; ============================================================================

(defn- set-updated-at! [task-id ts]
  (let [^js stmt (.prepare (db/db) "UPDATE tasks SET updated_at = ? WHERE id = ?")]
    (.run stmt ts task-id)))

(deftest list-tasks-min-priority-filter-test
  (let [repo "/tmp/lt-minprio"
        board (boards/get-or-create-board! repo)
        _lo (boards/create-task! {:repo-path repo :title "lo" :priority -1})
        mid (boards/create-task! {:repo-path repo :title "mid" :priority 2})
        hi (boards/create-task! {:repo-path repo :title "hi" :priority 5})]
    (is (= (mapv :id [hi mid]) (mapv :id (boards/list-tasks (:id board) {:min-priority 2}))))
    (is (= 3 (count (boards/list-tasks (:id board) {:min-priority -1}))))))

(deftest list-tasks-min-priority-rejects-non-integer-test
  (is (thrown-with-msg? js/Error #"min_priority must be an integer"
                        (boards/list-tasks "b" {:min-priority "high"}))))

(deftest list-tasks-search-filter-test
  (let [repo "/tmp/lt-search"
        board (boards/get-or-create-board! repo)
        a (boards/create-task! {:repo-path repo :title "Fix Login bug"})
        _b (boards/create-task! {:repo-path repo :title "Refactor db"})
        c (boards/create-task! {:repo-path repo :title "login page styling"})
        d (boards/create-task! {:repo-path repo :title "100% coverage_push"})]
    (is (= (mapv :id [a c]) (mapv :id (boards/list-tasks (:id board) {:search "LOGIN"}))))
    (testing "LIKE wildcards in the search string match literally"
      (is (= [] (boards/list-tasks (:id board) {:search "1%0"})))
      (is (= [] (boards/list-tasks (:id board) {:search "%_"})))
      (is (= [(:id d)] (mapv :id (boards/list-tasks (:id board) {:search "e_p"})))))))

(deftest list-tasks-updated-since-filter-test
  (let [repo "/tmp/lt-since"
        board (boards/get-or-create-board! repo)
        old (boards/create-task! {:repo-path repo :title "old"})
        edge (boards/create-task! {:repo-path repo :title "edge"})
        new (boards/create-task! {:repo-path repo :title "new"})]
    (set-updated-at! (:id old) "2026-01-01T00:00:00.000Z")
    (set-updated-at! (:id edge) "2026-02-01T12:00:00.000Z")
    (set-updated-at! (:id new) "2026-03-01T00:00:00.000Z")
    (testing "inclusive bound, full timestamp"
      (is (= (mapv :id [edge new])
             (mapv :id (boards/list-tasks (:id board) {:updated-since "2026-02-01T12:00:00Z"})))))
    (testing "timezone offsets are normalised to UTC before comparing"
      (is (= (mapv :id [edge new])
             (mapv :id (boards/list-tasks (:id board) {:updated-since "2026-02-01T14:00:00+02:00"})))))
    (testing "date-only is midnight UTC"
      (is (= [(:id new)]
             (mapv :id (boards/list-tasks (:id board) {:updated-since "2026-02-02"})))))))

(deftest list-tasks-updated-since-rejects-garbage-test
  (is (thrown-with-msg? js/Error #"updated_since must be an ISO-8601 timestamp"
                        (boards/list-tasks "b" {:updated-since "yesterday"})))
  (is (thrown-with-msg? js/Error #"updated_since must be an ISO-8601 timestamp"
                        (boards/list-tasks "b" {:updated-since "2026-13-45"})))
  (testing "a time without a timezone is ambiguous and rejected"
    (is (thrown-with-msg? js/Error #"updated_since must be an ISO-8601 timestamp"
                          (boards/list-tasks "b" {:updated-since "2026-02-01T10:00:00"})))))

(deftest query-tasks-limit-and-total-test
  (let [repo "/tmp/qt-limit"
        board (boards/get-or-create-board! repo)
        a (boards/create-task! {:repo-path repo :title "a" :priority 1})
        b (boards/create-task! {:repo-path repo :title "b" :priority 3})
        _c (boards/create-task! {:repo-path repo :title "c"})]
    (testing "limit applies after ordering; total is the pre-limit count"
      (let [result (boards/query-tasks (:id board) {:limit 2})]
        (is (= 3 (:total result)))
        (is (= (mapv :id [b a]) (mapv :id (:tasks result))))))
    (testing "no limit returns everything"
      (is (= 3 (count (:tasks (boards/query-tasks (:id board) {}))))))))

(deftest query-tasks-rejects-bad-limit-test
  (is (thrown-with-msg? js/Error #"limit must be a positive integer"
                        (boards/query-tasks "b" {:limit 0})))
  (is (thrown-with-msg? js/Error #"limit must be a positive integer"
                        (boards/query-tasks "b" {:limit "5"}))))

(deftest query-tasks-fields-projection-test
  (let [repo "/tmp/qt-fields"
        board (boards/get-or-create-board! repo)
        dep (boards/create-task! {:repo-path repo :title "dep" :priority 1})
        t (boards/create-task! {:repo-path repo :title "t" :tags ["x"] :blocked-by [(:id dep)]})]
    (testing "projects to requested fields plus id, using enriched values"
      (is (= [{:id (:id dep) :title "dep" :status "pending" :priority 1}
              {:id (:id t) :title "t" :status "blocked" :priority 0}]
             (:tasks (boards/query-tasks (:id board) {:fields ["title" "status" "priority"]})))))
    (testing "computed blocked_by and tags are selectable, snake_case or keyword"
      (is (= {:id (:id t) :blocked-by [(:id dep)] :tags ["x"]}
             (second (:tasks (boards/query-tasks (:id board) {:fields ["blocked_by" :tags]}))))))
    (testing "unknown fields are rejected with the allowed list"
      (is (thrown-with-msg? js/Error #"Unknown fields: bogus\. Allowed: .*notes"
                            (boards/query-tasks (:id board) {:fields ["bogus"]}))))))

(deftest query-tasks-notes-test
  (let [repo "/tmp/qt-notes"
        board (boards/get-or-create-board! repo)
        t (boards/create-task! {:repo-path repo :title "t"})
        _ (boards/add-note! {:task-id (:id t) :author "me" :content "hello"})]
    (testing "notes in fields fetches notes"
      (is (= ["hello"] (mapv :content (-> (boards/query-tasks (:id board) {:fields ["notes"]})
                                          :tasks first :notes)))))
    (testing "include_notes keeps notes alongside a projection"
      (is (= #{:id :title :notes}
             (set (keys (first (:tasks (boards/query-tasks (:id board) {:fields ["title"] :include-notes true}))))))))
    (testing "notes are omitted by default"
      (is (= #{:id :title}
             (set (keys (first (:tasks (boards/query-tasks (:id board) {:fields ["title"]}))))))))
    (testing "include_notes without fields returns full tasks with notes"
      (is (= "hello" (-> (boards/query-tasks (:id board) {:include-notes true})
                         :tasks first :notes first :content))))))

;; ============================================================================
;; Claim leases (a claim lapses after N hours without task activity)
;; ============================================================================

(def ^:private t0 "2026-01-01T00:00:00.000Z")

(defn- hours-after-t0 [h]
  (.toISOString (js/Date. (+ (js/Date.parse t0) (* h 3600000)))))

(defn- at
  "Run f with util/now-iso pinned `h` hours after t0 and a 4h claim lease."
  [h f]
  (with-redefs [util/now-iso (constantly (hours-after-t0 h))
                config/claim-lease-hours (constantly 4)]
    (f)))

(defn- claimed-task!
  "Create a task in `repo` and have `worker` claim it at t0 (-> in_progress)."
  [repo worker]
  (at 0 (fn []
          (let [task (boards/create-task! {:repo-path repo :title "t"})]
            (boards/take-task! {:task-id (:id task) :worker-name worker})))))

(deftest claim-stale-flag-test
  (let [task (claimed-task! "/tmp/lease-flag" "alice")
        unclaimed (at 0 #(boards/create-task! {:repo-path "/tmp/lease-flag" :title "u"}))]
    (is (false? (at 0 #(:claim-stale (boards/get-task (:id task))))))
    (is (false? (at 3.9 #(:claim-stale (boards/get-task (:id task))))))
    (is (true? (at 4 #(:claim-stale (boards/get-task (:id task))))))
    (is (false? (at 10 #(:claim-stale (boards/get-task (:id unclaimed))))))))

(deftest claim-lease-renewed-by-add-note-test
  (let [task (claimed-task! "/tmp/lease-note" "alice")]
    (at 3 #(boards/add-note! {:task-id (:id task) :author "alice" :content "still here"}))
    (is (false? (at 6 #(:claim-stale (boards/get-task (:id task))))))
    (is (true? (at 7 #(:claim-stale (boards/get-task (:id task))))))))

(deftest claim-lease-renewed-by-update-task-test
  (let [task (claimed-task! "/tmp/lease-update" "alice")]
    (at 3 #(boards/update-task! (:id task) {:description "progress"}))
    (is (false? (at 6 #(:claim-stale (boards/get-task (:id task))))))
    (is (= "alice" (:worker-name (at 6 #(boards/get-task (:id task))))))))

(deftest status-change-still-releases-claim-test
  (let [task (claimed-task! "/tmp/lease-release" "alice")
        updated (at 5 #(boards/update-task! (:id task) {:status "testing"}))]
    (is (nil? (:worker-name updated)))
    (is (false? (:claim-stale updated)))))

(deftest take-task-explicit-respects-live-claim-test
  (let [task (claimed-task! "/tmp/lease-live" "alice")]
    (is (thrown-with-msg? js/Error #"already claimed by alice"
                          (at 3 #(boards/take-task! {:task-id (:id task) :worker-name "bob"
                                                     :status "in_progress"}))))))

(deftest take-task-explicit-takes-over-lapsed-claim-test
  (let [task (claimed-task! "/tmp/lease-explicit" "alice")
        taken (at 5 #(boards/take-task! {:task-id (:id task) :worker-name "bob"
                                         :status "in_progress"}))
        notes (boards/list-notes (:id task))]
    (is (= "bob" (:worker-name taken)))
    (is (false? (:claim-stale taken)))
    (is (= ["Claim taken over from alice (lease expired, idle 5h)"] (mapv :content notes)))
    (is (= ["bob"] (mapv :author notes)))))

(deftest take-task-takeover-note-precedes-claim-note-test
  (let [task (claimed-task! "/tmp/lease-notes" "alice")]
    (at 4.5 #(boards/take-task! {:task-id (:id task) :worker-name "bob"
                                 :status "in_progress" :note "resuming"}))
    (is (= ["Claim taken over from alice (lease expired, idle 4.5h)" "resuming"]
           (mapv :content (boards/list-notes (:id task)))))))

(deftest take-task-reclaiming-own-lapsed-claim-adds-no-note-test
  (let [task (claimed-task! "/tmp/lease-self" "alice")
        taken (at 5 #(boards/take-task! {:task-id (:id task) :worker-name "alice"
                                         :status "in_progress"}))]
    (is (= "alice" (:worker-name taken)))
    (is (empty? (boards/list-notes (:id task))))))

(deftest take-task-auto-assign-skips-live-claims-test
  (let [repo "/tmp/lease-auto-live"]
    (claimed-task! repo "alice")
    (is (nil? (at 3 #(boards/take-task! {:repo-path repo :worker-name "bob"
                                         :status "in_progress"}))))))

(deftest take-task-auto-assign-takes-over-lapsed-claim-test
  (let [repo "/tmp/lease-auto"
        task (claimed-task! repo "alice")
        taken (at 6 #(boards/take-task! {:repo-path repo :worker-name "bob"
                                         :status "in_progress"}))]
    (is (= (:id task) (:id taken)))
    (is (= "bob" (:worker-name taken)))
    (is (= ["Claim taken over from alice (lease expired, idle 6h)"]
           (mapv :content (boards/list-notes (:id task)))))))

(deftest list-tasks-stale-filter-test
  (let [repo "/tmp/lease-list"
        board (boards/get-or-create-board! repo)
        stale (claimed-task! repo "alice")
        fresh (at 3 #(boards/take-task! {:task-id (:id (boards/create-task! {:repo-path repo :title "f"}))
                                         :worker-name "bob"}))
        _unclaimed (at 0 #(boards/create-task! {:repo-path repo :title "u"}))]
    (is (= [(:id stale)] (at 5 #(mapv :id (boards/list-tasks (:id board) {:stale true})))))
    (is (= #{(:id stale) (:id fresh)}
           (at 5 #(set (map :id (filter :worker-name (boards/list-tasks (:id board) {})))))))))

;; Checklist (ordered per-task "owed" verification items)
;; ============================================================================

(deftest create-task-checklist-defaults-test
  (let [task (boards/create-task! {:repo-path "/tmp/cl-default" :title "t"})]
    (is (= [] (:checklist task)))
    (is (true? (:checklist-complete task)))))

(deftest create-task-checklist-test
  (let [task (boards/create-task! {:repo-path "/tmp/cl-create" :title "t"
                                   :checklist [" unit " "integration" "live" "review" "unit"]})]
    (testing "items are trimmed, deduped, unticked and kept in the given order"
      (is (= [{:item "unit" :done false} {:item "integration" :done false}
              {:item "live" :done false} {:item "review" :done false}]
             (:checklist task))))
    (testing "an unticked checklist is not complete"
      (is (false? (:checklist-complete task))))
    (testing "get-task returns the same checklist"
      (is (= (:checklist task) (:checklist (boards/get-task (:id task))))))))

(deftest create-task-rejects-blank-checklist-item-test
  (is (thrown-with-msg? js/Error #"blank"
                        (boards/create-task! {:repo-path "/tmp/cl-blank" :title "t"
                                              :checklist ["unit" "  "]}))))

(deftest update-task-checklist-merge-test
  (let [task (boards/create-task! {:repo-path "/tmp/cl-merge" :title "t"
                                   :checklist ["unit" "integration" "live"]})]
    (testing "omitting checklist leaves it untouched"
      (is (= (:checklist task) (:checklist (boards/update-task! (:id task) {:title "x"})))))
    (testing "existing items get their done flag set; new items are appended"
      (is (= [{:item "unit" :done true} {:item "integration" :done false}
              {:item "live" :done false} {:item "review" :done false}]
             (:checklist (boards/update-task! (:id task)
                                              {:checklist [{:item " review "}
                                                           {:item "unit" :done true}]})))))
    (testing "an item can be unticked again"
      (is (= {:item "unit" :done false}
             (first (:checklist (boards/update-task! (:id task)
                                                     {:checklist [{:item "unit" :done false}]}))))))
    (testing "omitting :done on an existing item keeps its flag"
      (boards/update-task! (:id task) {:checklist [{:item "live" :done true}]})
      (is (= {:item "live" :done true}
             (nth (:checklist (boards/update-task! (:id task) {:checklist [{:item "live"}]})) 2))))))

(deftest update-task-checklist-complete-test
  (let [task (boards/create-task! {:repo-path "/tmp/cl-complete" :title "t"
                                   :checklist ["unit" "review"]})
        updated (boards/update-task! (:id task) {:checklist [{:item "unit" :done true}
                                                             {:item "review" :done true}]})]
    (is (true? (:checklist-complete updated)))))

(deftest update-task-remove-checklist-items-test
  (let [task (boards/create-task! {:repo-path "/tmp/cl-remove" :title "t"
                                   :checklist ["unit" "integration" "live"]})]
    (testing "removes the named items (trimmed), ignoring unknown ones"
      (is (= ["unit" "live"]
             (mapv :item (:checklist (boards/update-task! (:id task)
                                                          {:remove-checklist-items [" integration " "nope"]}))))))
    (testing "removal happens before merge, so remove+add re-appends the item"
      (is (= ["live" "unit"]
             (mapv :item (:checklist (boards/update-task! (:id task)
                                                          {:remove-checklist-items ["unit"]
                                                           :checklist [{:item "unit"}]}))))))))

(deftest update-task-checklist-validation-test
  (let [task (boards/create-task! {:repo-path "/tmp/cl-validate" :title "t" :checklist ["unit"]})]
    (testing "blank item names are rejected"
      (is (thrown-with-msg? js/Error #"blank"
                            (boards/update-task! (:id task) {:checklist [{:item " " :done true}]}))))
    (testing "non-boolean done is rejected"
      (is (thrown-with-msg? js/Error #"done must be a boolean"
                            (boards/update-task! (:id task) {:checklist [{:item "unit" :done "yes"}]}))))
    (testing "a rejected update changes nothing"
      (is (= [{:item "unit" :done false}] (:checklist (boards/get-task (:id task))))))))

(deftest moving-to-done-with-unticked-items-is-allowed-test
  (let [task (boards/create-task! {:repo-path "/tmp/cl-done" :title "t" :checklist ["live"]})
        updated (boards/update-task! (:id task) {:status "done"})]
    (is (= "done" (:status updated)))
    (is (false? (:checklist-complete updated)))))

(deftest list-tasks-carries-checklists-test
  (let [repo "/tmp/cl-list"
        board (boards/get-or-create-board! repo)
        _a (boards/create-task! {:repo-path repo :title "a" :checklist ["unit"]})
        _b (boards/create-task! {:repo-path repo :title "b"})]
    (is (= [[{:item "unit" :done false}] []]
           (mapv :checklist (boards/list-tasks (:id board) {}))))))

(deftest checklist-deleted-with-task-test
  (let [task (boards/create-task! {:repo-path "/tmp/cl-cascade" :title "t" :checklist ["unit"]})]
    (.run (.prepare (db/db) "DELETE FROM tasks WHERE id = ?") (:id task))
    (is (= 0 (.-n (.get (.prepare (db/db) "SELECT COUNT(*) AS n FROM task_checklist WHERE task_id = ?")
                        (:id task)))))))

(deftest unticked-checklist-items-test
  (is (= ["live" "review"]
         (boards/unticked-checklist-items {:checklist [{:item "unit" :done true}
                                                       {:item "live" :done false}
                                                       {:item "review" :done false}]})))
  (is (= [] (boards/unticked-checklist-items {:checklist []}))))

(deftest checklist-is-an-allowed-update-and-graph-field-test
  (is (contains? boards/update-task-allowed-keys :checklist))
  (is (contains? boards/update-task-allowed-keys :remove-checklist-items))
  (is (contains? boards/dep-graph-fields :checklist))
  (is (contains? boards/dep-graph-fields :checklist-complete)))

;; Commits (structured commit hashes attached to a task)
;; ============================================================================

(deftest normalize-sha-test
  (is (= "abc1234" (boards/normalize-sha "  ABC1234 ")))
  (is (= "0123456789abcdef0123456789abcdef01234567"
         (boards/normalize-sha "0123456789ABCDEF0123456789abcdef01234567"))))

(deftest normalize-sha-rejects-invalid-test
  (doseq [bad ["" "  " "abc" "xyz1234" "abc 123" "0123456789abcdef0123456789abcdef012345678" nil 1234]]
    (is (thrown-with-msg? js/Error #"Invalid commit sha"
                          (boards/normalize-sha bad))
        (pr-str bad))))

(deftest create-task-commits-test
  (testing "defaults to empty"
    (is (= [] (:commits (boards/create-task! {:repo-path "/tmp/c-create" :title "t"})))))
  (testing "stored normalized, deduped, in insertion order"
    (is (= ["ffff111" "aaaa222"]
           (:commits (boards/create-task! {:repo-path "/tmp/c-create" :title "t"
                                           :add-commits ["FFFF111" "aaaa222" " ffff111 "]}))))))

(deftest create-task-rejects-invalid-commit-test
  (is (thrown-with-msg? js/Error #"Invalid commit sha"
                        (boards/create-task! {:repo-path "/tmp/c-bad" :title "t"
                                              :add-commits ["not-a-sha"]})))
  (is (= [] (boards/list-tasks (:id (boards/get-or-create-board! "/tmp/c-bad")) {}))))

(deftest update-task-commits-test
  (let [task (boards/create-task! {:repo-path "/tmp/c-update" :title "t" :add-commits ["bbbb111"]})]
    (testing "add-commits appends and dedupes"
      (is (= ["bbbb111" "cccc222" "aaaa333"]
             (:commits (boards/update-task! (:id task) {:add-commits ["cccc222" "BBBB111" "aaaa333"]})))))
    (testing "omitting commits leaves them unchanged"
      (is (= ["bbbb111" "cccc222" "aaaa333"]
             (:commits (boards/update-task! (:id task) {:title "renamed"})))))
    (testing "remove-commits removes (normalized)"
      (is (= ["bbbb111" "aaaa333"]
             (:commits (boards/update-task! (:id task) {:remove-commits [" CCCC222"]})))))
    (testing "invalid sha rejects the whole update"
      (is (thrown-with-msg? js/Error #"Invalid commit sha"
                            (boards/update-task! (:id task) {:title "x" :add-commits ["zz"]})))
      (is (= "renamed" (:title (boards/get-task (:id task))))))))

(deftest list-tasks-commit-filter-test
  (let [repo "/tmp/c-list"
        board (boards/get-or-create-board! repo)
        full "0123456789abcdef0123456789abcdef01234567"
        a (boards/create-task! {:repo-path repo :title "a" :add-commits [full]})
        b (boards/create-task! {:repo-path repo :title "b" :add-commits ["fedcba98"]})
        _c (boards/create-task! {:repo-path repo :title "c"})
        ids-for (fn [commit] (mapv :id (boards/list-tasks (:id board) {:commit commit})))]
    (testing "short query matches stored full hash"
      (is (= [(:id a)] (ids-for "0123456"))))
    (testing "full query matches stored short hash"
      (is (= [(:id b)] (ids-for "FEDCBA98765432100000000000000000000000ab"))))
    (testing "exact match"
      (is (= [(:id a)] (ids-for full))))
    (testing "no match"
      (is (= [] (ids-for "1111111"))))))

(deftest commits-are-allowed-update-and-graph-fields-test
  (is (contains? boards/update-task-allowed-keys :add-commits))
  (is (contains? boards/update-task-allowed-keys :remove-commits))
  (is (contains? boards/dep-graph-fields :commits)))

(deftest dep-graph-commits-field-test
  (let [repo "/tmp/c-graph"
        a (boards/create-task! {:repo-path repo :title "A" :add-commits ["abcd1234"]})
        b (boards/create-task! {:repo-path repo :title "B" :blocked-by [(:id a)]})
        [entry] (boards/get-upstream (:id b) {:fields [:commits]})]
    (is (= ["abcd1234"] (:commits entry)))))

;; ============================================================================
;; Parent / umbrella links (grouping only; distinct from blocked_by)
;; ============================================================================

(deftest create-task-parent-test
  (let [repo "/tmp/p-create"
        parent (boards/create-task! {:repo-path repo :title "diagnosis"})]
    (testing "defaults to nil"
      (is (nil? (:parent-id parent))))
    (testing "is stored when given"
      (is (= (:id parent) (:parent-id (boards/create-task! {:repo-path repo :title "fix"
                                                            :parent-id (:id parent)})))))
    (testing "blank parent is stored as nil"
      (is (nil? (:parent-id (boards/create-task! {:repo-path repo :title "fix" :parent-id ""})))))
    (testing "unknown parent is rejected"
      (is (thrown-with-msg? js/Error #"Parent task not found"
                            (boards/create-task! {:repo-path repo :title "fix" :parent-id "nope"}))))))

(deftest parent-must-be-on-same-board-test
  (let [other (boards/create-task! {:repo-path "/tmp/p-board-a" :title "elsewhere"})]
    (is (thrown-with-msg? js/Error #"same board"
                          (boards/create-task! {:repo-path "/tmp/p-board-b" :title "fix"
                                                :parent-id (:id other)})))))

(deftest update-task-parent-test
  (let [repo "/tmp/p-update"
        parent (boards/create-task! {:repo-path repo :title "diagnosis"})
        task (boards/create-task! {:repo-path repo :title "fix"})]
    (testing "sets the parent"
      (is (= (:id parent) (:parent-id (boards/update-task! (:id task) {:parent-id (:id parent)})))))
    (testing "omitting parent leaves it unchanged"
      (is (= (:id parent) (:parent-id (boards/update-task! (:id task) {:title "renamed"})))))
    (testing "blank clears it"
      (is (nil? (:parent-id (boards/update-task! (:id task) {:parent-id ""})))))
    (testing "nil clears it"
      (boards/update-task! (:id task) {:parent-id (:id parent)})
      (is (nil? (:parent-id (boards/update-task! (:id task) {:parent-id nil})))))
    (testing "unknown parent is rejected"
      (is (thrown-with-msg? js/Error #"Parent task not found"
                            (boards/update-task! (:id task) {:parent-id "nope"}))))))

(deftest update-task-parent-rejects-cycles-test
  (let [repo "/tmp/p-cycle"
        a (boards/create-task! {:repo-path repo :title "a"})
        b (boards/create-task! {:repo-path repo :title "b" :parent-id (:id a)})
        c (boards/create-task! {:repo-path repo :title "c" :parent-id (:id b)})]
    (testing "a task cannot be its own parent"
      (is (thrown-with-msg? js/Error #"cycle"
                            (boards/update-task! (:id a) {:parent-id (:id a)}))))
    (testing "a task cannot become a child of its own descendant"
      (is (thrown-with-msg? js/Error #"cycle"
                            (boards/update-task! (:id a) {:parent-id (:id c)})))
      (is (nil? (:parent-id (boards/get-task (:id a))))))
    (testing "re-parenting within the tree without a cycle is fine"
      (is (= (:id a) (:parent-id (boards/update-task! (:id c) {:parent-id (:id a)})))))))

(deftest children-progress-summary-test
  (let [repo "/tmp/p-children"
        parent (boards/create-task! {:repo-path repo :title "diagnosis"})
        kids (mapv #(boards/create-task! {:repo-path repo :title (str "fix " %) :parent-id (:id parent)})
                   (range 4))]
    (boards/update-task! (:id (kids 0)) {:status "done"})
    (boards/update-task! (:id (kids 1)) {:status "done"})
    (boards/update-task! (:id (kids 2)) {:status "rejected"})
    (testing "parent carries total (excluding rejected) and done counts"
      (is (= {:total 3 :done 2} (:children (boards/get-task (:id parent))))))
    (testing "childless tasks carry no summary"
      (is (nil? (:children (boards/get-task (:id (kids 3)))))))))

(deftest parent-does-not-block-claiming-test
  (let [repo "/tmp/p-claim"
        parent (boards/create-task! {:repo-path repo :title "diagnosis"})
        child (boards/create-task! {:repo-path repo :title "fix" :parent-id (:id parent)})]
    (is (= "pending" (:status child)))
    (is (= [] (:blocked-by child)))
    (is (= (:id child) (:id (boards/take-task! {:task-id (:id child) :worker-name "w"}))))))

(deftest list-tasks-parent-filter-test
  (let [repo "/tmp/p-list"
        board (boards/get-or-create-board! repo)
        parent (boards/create-task! {:repo-path repo :title "diagnosis"})
        kid (boards/create-task! {:repo-path repo :title "fix" :parent-id (:id parent)})
        _other (boards/create-task! {:repo-path repo :title "other"})]
    (is (= [(:id kid)] (mapv :id (boards/list-tasks (:id board) {:parent-id (:id parent)}))))))

(deftest parent-is-an-allowed-update-and-graph-field-test
  (is (contains? boards/update-task-allowed-keys :parent-id))
  (is (contains? boards/dep-graph-fields :parent-id))
  (is (contains? boards/dep-graph-fields :children)))

(deftest parent-id-accepts-prefixes-test
  (let [repo "/tmp/parent-prefix"
        parent (boards/create-task! {:repo-path repo :title "umbrella"})
        prefix (subs (:id parent) 0 8)
        child (boards/create-task! {:repo-path repo :title "fix" :parent-id prefix})
        other (boards/create-task! {:repo-path repo :title "fix 2"})]
    (testing "create-task! resolves a parent-id prefix to the full id"
      (is (= (:id parent) (:parent-id child))))
    (testing "update-task! resolves a parent-id prefix to the full id"
      (is (= (:id parent) (:parent-id (boards/update-task! (:id other) {:parent-id prefix})))))
    (testing "list-tasks parent-id filter accepts a prefix"
      (is (= #{(:id child) (:id other)}
             (set (map :id (boards/list-tasks (:board-id parent) {:parent-id prefix}))))))))

;; ============================================================================
;; Status transition log & throughput stats
;; ============================================================================

(def ^:private base-ms (.getTime (js/Date. "2026-01-01T12:00:00.000Z")))

(defn- iso-at
  "ISO timestamp `mins` minutes after the 12:00 UTC base time (negative = before)."
  [mins]
  (.toISOString (js/Date. (+ base-ms (* mins 60000)))))

(defn- at-minute
  "Run f with util/now-iso pinned to `mins` minutes after the base time."
  [mins f]
  (with-redefs [util/now-iso (constantly (iso-at mins))]
    (f)))

(defn- events-of [task-id]
  (mapv #(select-keys % [:from-status :to-status :worker-name :created-at])
        (boards/list-task-status-events task-id)))

(deftest classify-transition-test
  (are [from to expected]
       (= expected (boards/classify-transition db/default-board-statuses from to))
    nil           "pending"     :created
    nil           "in_progress" :created
    "pending"     "in_progress" :advanced
    "pending"     "needs_owner" :advanced
    "in_progress" "in_review"   :advanced
    "in_progress" "testing"     :advanced
    "in_review"   "in_progress" :reverted
    "testing"     "in_progress" :reverted
    "testing"     "ready"       :reverted
    "plan_review" "planning"    :reverted
    "in_progress" "pending"     :reverted
    "in_progress" "done"        :done
    "pending"     "done"        :done
    "rejected"    "done"        :done
    "in_review"   "rejected"    :rejected
    "pending"     "rejected"    :rejected
    "done"        "rejected"    :rejected
    "done"        "in_progress" :reopened
    "done"        "pending"     :reopened
    "rejected"    "pending"     :reopened
    "blocked"     "pending"     :moved
    "pending"     "mystery"     :moved))

(deftest classify-transition-uses-board-order-test
  (are [statuses from to expected]
       (= expected (boards/classify-transition statuses from to))
    ["todo" "doing" "done"]    "doing" "todo"  :reverted
    ["todo" "doing" "done"]    "todo"  "doing" :advanced
    ["doing" "todo" "done"]    "doing" "todo"  :advanced
    ["todo" "doing" "done"]    "done"  "todo"  :reopened
    ["todo" "doing" "shipped"] "doing" "todo"  :reverted))

(deftest create-task-records-created-event-test
  (let [task (at-minute 0 #(boards/create-task! {:repo-path "/tmp/ev-create" :title "t"}))]
    (is (= [{:from-status nil :to-status "pending" :worker-name nil :created-at (iso-at 0)}]
           (events-of (:id task))))))

(deftest take-task-records-event-only-on-status-change-test
  (let [repo "/tmp/ev-take"
        task (at-minute 0 #(boards/create-task! {:repo-path repo :title "t"}))]
    (at-minute 5 #(boards/take-task! {:repo-path repo :worker-name "alice"}))
    (at-minute 10 #(boards/update-task! (:id task) {:status "in_review"}))
    ;; Claiming in place (move_to = queue) is not a transition.
    (at-minute 15 #(boards/take-task! {:task-id (:id task) :worker-name "rev"
                                :status "in_review" :move-to "in_review"}))
    (is (= [{:from-status nil :to-status "pending" :worker-name nil :created-at (iso-at 0)}
            {:from-status "pending" :to-status "in_progress" :worker-name "alice" :created-at (iso-at 5)}
            {:from-status "in_progress" :to-status "in_review" :worker-name "alice" :created-at (iso-at 10)}]
           (events-of (:id task))))))

(deftest update-task-records-event-only-on-status-change-test
  (let [task (at-minute 0 #(boards/create-task! {:repo-path "/tmp/ev-update" :title "t"}))]
    (at-minute 1 #(boards/update-task! (:id task) {:title "renamed"}))
    (at-minute 2 #(boards/update-task! (:id task) {:status "pending"}))
    (at-minute 3 #(boards/update-task! (:id task) {:status "done" :note "shipped" :author "bob"}))
    (is (= [{:from-status nil :to-status "pending" :worker-name nil :created-at (iso-at 0)}
            {:from-status "pending" :to-status "done" :worker-name "bob" :created-at (iso-at 3)}]
           (events-of (:id task))))))

(deftest update-task-invalid-status-records-no-event-test
  (let [task (boards/create-task! {:repo-path "/tmp/ev-invalid" :title "t"})]
    (is (thrown? js/Error (boards/update-task! (:id task) {:status "nope"})))
    (is (= 1 (count (events-of (:id task)))))))

(deftest status-events-cascade-on-task-delete-test
  (let [task (boards/create-task! {:repo-path "/tmp/ev-cascade" :title "t"})]
    (.run (.prepare (db/db) "DELETE FROM tasks WHERE id = ?") (:id task))
    (is (= [] (events-of (:id task))))))

(defn- run-lifecycle!
  "Create a task at minute `created`, then apply [[mins status] ...] via update-task!."
  [repo title created steps]
  (let [task (at-minute created #(boards/create-task! {:repo-path repo :title title}))]
    (doseq [[mins status] steps]
      (at-minute mins #(boards/update-task! (:id task) {:status status})))
    task))

(deftest board-stats-empty-board-has-zero-buckets-test
  (let [board (boards/get-or-create-board! "/tmp/stats-empty")
        stats (at-minute 0 #(boards/board-stats (:id board) {}))]
    (is (= 24 (:hours stats)))
    (is (= 60 (:bucket-minutes stats)))
    (is (= (iso-at (* -24 60)) (:window-start stats)))
    (is (= (iso-at 0) (:window-end stats)))
    (is (= (mapv #(iso-at (* 60 (- % 24))) (range 24))
           (mapv :start (:buckets stats))))
    (is (= {:start (iso-at -60) :created 0 :advanced 0 :done 0 :reverted 0 :rejected 0 :reopened 0}
           (last (:buckets stats))))
    (is (= {:created 0 :advanced 0 :done 0 :reverted 0 :rejected 0 :reopened 0}
           (:totals stats)))
    (is (= 0 (get-in stats [:rates-per-hour :done])))
    (is (nil? (:median-cycle-minutes stats)))
    (is (= 0 (:cycle-sample-size stats)))))

(deftest board-stats-unknown-board-test
  (is (nil? (boards/board-stats "no-such-board" {}))))

(deftest board-stats-buckets-and-totals-test
  (let [repo "/tmp/stats-buckets"
        ;; Created and finished before the 3h window: invisible.
        _old (run-lifecycle! repo "old" -400 [[-300 "in_progress"] [-250 "done"]])
        ;; Created in bucket 0 (-180..-120), started bucket 1, done bucket 2.
        a (run-lifecycle! repo "a" -170 [[-100 "in_progress"] [-30 "done"]])
        ;; Reverted twice, then rejected - all in the last bucket.
        _b (run-lifecycle! repo "b" -50 [[-40 "in_progress"] [-35 "in_review"]
                                         [-20 "in_progress"] [-10 "ready"] [-5 "rejected"]])
        ;; Finished before the window, reopened in bucket 1.
        _c (run-lifecycle! repo "c" -200 [[-190 "done"] [-90 "in_progress"]])
        ;; Another board's activity never leaks in.
        _other (run-lifecycle! "/tmp/stats-other" "x" -10 [[-5 "done"]])
        stats (at-minute 0 #(boards/board-stats (:board-id a) {:hours 3 :bucket-minutes 60}))]
    (is (= [{:start (iso-at -180) :created 1 :advanced 0 :done 0 :reverted 0 :rejected 0 :reopened 0}
            {:start (iso-at -120) :created 0 :advanced 1 :done 0 :reverted 0 :rejected 0 :reopened 1}
            {:start (iso-at -60) :created 1 :advanced 2 :done 1 :reverted 2 :rejected 1 :reopened 0}]
           (:buckets stats)))
    (is (= {:created 2 :advanced 3 :done 1 :reverted 2 :rejected 1 :reopened 1}
           (:totals stats)))
    (is (= {:created 0.67 :advanced 1 :done 0.33 :reverted 0.67 :rejected 0.33 :reopened 0.33}
           (:rates-per-hour stats)))))

(deftest board-stats-event-at-window-edges-test
  (let [repo "/tmp/stats-edges"
        a (run-lifecycle! repo "start-edge" -60 [])
        _b (run-lifecycle! repo "end-edge" 0 [])
        _c (run-lifecycle! repo "just-before" -61 [])
        stats (at-minute 0 #(boards/board-stats (:board-id a) {:hours 1 :bucket-minutes 30}))]
    (is (= [1 1] (mapv :created (:buckets stats))))))

(deftest board-stats-median-cycle-time-test
  (let [repo "/tmp/stats-median"
        ;; 30 min from FIRST in_progress to done (the bounce back is ignored).
        a (run-lifecycle! repo "a" -200 [[-100 "in_progress"] [-90 "in_review"]
                                         [-85 "in_progress"] [-70 "done"]])
        ;; 10 min.
        _b (run-lifecycle! repo "b" -50 [[-40 "in_progress"] [-30 "done"]])
        ;; 130 min: started before the 2h window but finished inside it.
        _c (run-lifecycle! repo "c" -300 [[-150 "in_progress"] [-20 "done"]])
        ;; Done without ever being in_progress: excluded from the sample.
        _d (run-lifecycle! repo "d" -50 [[-45 "done"]])
        ;; Done before the window: excluded.
        _e (run-lifecycle! repo "e" -500 [[-400 "in_progress"] [-390 "done"]])
        stats (at-minute 0 #(boards/board-stats (:board-id a) {:hours 2}))]
    (is (= 30 (:median-cycle-minutes stats)))
    (is (= 3 (:cycle-sample-size stats)))))

(deftest board-stats-median-even-sample-test
  (let [repo "/tmp/stats-median-even"
        a (run-lifecycle! repo "a" -50 [[-40 "in_progress"] [-30 "done"]])
        _b (run-lifecycle! repo "b" -50 [[-45 "in_progress"] [-25 "done"]])
        stats (at-minute 0 #(boards/board-stats (:board-id a) {:hours 1}))]
    (is (= 15 (:median-cycle-minutes stats)))))

(deftest board-stats-validates-opts-test
  (let [board (boards/get-or-create-board! "/tmp/stats-validate")]
    (are [opts] (thrown-with-msg? js/Error #"hours|bucket_minutes"
                                  (boards/board-stats (:id board) opts))
      {:hours 0}
      {:hours -1}
      {:hours 1.5}
      {:hours "24"}
      {:hours 721}
      {:bucket-minutes 0}
      {:bucket-minutes 7}
      {:hours 1 :bucket-minutes 90}
      {:hours 720 :bucket-minutes 1})))

(deftest board-stats-accepts-valid-opts-test
  (let [board (boards/get-or-create-board! "/tmp/stats-valid")]
    (are [opts n] (= n (count (:buckets (boards/board-stats (:id board) opts))))
      {:hours 1 :bucket-minutes 5}      12
      {:hours 1 :bucket-minutes 60}     1
      {:hours 168}                      168
      {:hours 720 :bucket-minutes 1440} 30
      {:hours nil :bucket-minutes nil}  24)))

;; ============================================================================
;; Releasing in-place claims & note author defaults
;; ============================================================================

(defn- claimed-in-place! [repo worker]
  (let [task (boards/create-task! {:repo-path repo :title "t"})]
    (boards/take-task! {:task-id (:id task) :status "pending" :move-to "pending"
                        :worker-name worker})))

(deftest release-task-clears-claim-without-status-change-test
  (let [task (claimed-in-place! "/tmp/release-basic" "tester")
        released (boards/release-task! (subs (:id task) 0 8) {:worker-name "tester"})]
    (is (nil? (:worker-name released)))
    (is (nil? (:worker-id released)))
    (is (= "pending" (:status released)))
    (testing "the task is claimable again"
      (is (= "fixer" (:worker-name (boards/take-task! {:task-id (:id task) :worker-name "fixer"})))))))

(deftest release-task-adds-note-attributed-to-worker-test
  (let [task (claimed-in-place! "/tmp/release-note" "tester")]
    (boards/release-task! (:id task) {:note "live run passed"})
    (is (= [["tester" "live run passed"]]
           (mapv (juxt :author :content) (boards/list-notes (:id task)))))))

(deftest release-task-refuses-another-workers-claim-test
  (let [task (claimed-in-place! "/tmp/release-other" "tester")]
    (is (thrown-with-msg? js/Error #"claimed by tester"
                          (boards/release-task! (:id task) {:worker-name "someone-else"})))))

(deftest release-task-on-unclaimed-task-is-a-no-op-test
  (let [task (boards/create-task! {:repo-path "/tmp/release-noop" :title "t"})]
    (is (nil? (:worker-name (boards/release-task! (:id task) {:worker-name "anyone"}))))))

(deftest update-task-release-flag-test
  (let [task (claimed-in-place! "/tmp/release-update" "reviewer")
        updated (boards/update-task! (:id task) {:release true :note "lgtm"})]
    (is (nil? (:worker-name updated)))
    (is (= [["reviewer" "lgtm"]]
           (mapv (juxt :author :content) (boards/list-notes (:id task)))))))

(deftest note-author-defaults-to-claim-worker-test
  (let [task (claimed-in-place! "/tmp/note-author" "triager")]
    (testing "add-note! without author uses the current worker"
      (is (= "triager" (:author (boards/add-note! {:task-id (:id task) :content "hi"})))))
    (testing "update-task! note without author uses the worker it releases"
      (boards/update-task! (:id task) {:status "ready" :note "triaged"})
      (is (= "triager" (:author (last (boards/list-notes (:id task)))))))
    (testing "an explicit author still wins"
      (is (= "dan" (:author (boards/add-note! {:task-id (:id task) :author "dan" :content "x"})))))))

(deftest release-is-an-allowed-update-key-test
  (is (contains? boards/update-task-allowed-keys :release)))

;; ============================================================================
;; board-active: compact "who is working on what" view
;; ============================================================================

(defn- active-at
  "board-active for repo's board at `mins` minutes after the base time."
  [repo mins opts]
  (at-minute mins #(boards/board-active (:id (boards/get-board-by-repo repo)) opts)))

(defn- active-row [repo mins opts task-id]
  (first (filter #(= (subs task-id 0 8) (:id %)) (:tasks (active-at repo mins opts)))))

(deftest board-active-selects-claimed-or-recently-changed-test
  (let [repo "/tmp/active-select"
        _old (at-minute 0 #(boards/create-task! {:repo-path repo :title "old idle"}))
        claimed (at-minute 0 #(boards/create-task! {:repo-path repo :title "claimed"}))
        recent (at-minute 0 #(boards/create-task! {:repo-path repo :title "recent"}))]
    (at-minute 1 #(boards/take-task! {:task-id (:id claimed) :worker-name "alice"}))
    (at-minute 50 #(boards/update-task! (:id recent) {:priority 2}))
    (testing "default since_min 30: claimed cards and cards changed in the last 30 minutes"
      (is (= #{(subs (:id claimed) 0 8) (subs (:id recent) 0 8)}
             (set (map :id (:tasks (active-at repo 60 {})))))))
    (testing "since_min widens the change window"
      (is (= 3 (:total (active-at repo 60 {:since-min 61})))))
    (testing "status filter"
      (is (= [(subs (:id claimed) 0 8)]
             (map :id (:tasks (active-at repo 60 {:status ["in_progress"]}))))))
    (testing "limit caps rows but total counts all matches"
      (let [result (active-at repo 60 {:limit 1})]
        (is (= 1 (count (:tasks result))))
        (is (= 2 (:total result)))))))

(deftest board-active-claimer-activity-ignores-others-test
  (let [repo "/tmp/active-claimer"
        task (at-minute 0 #(boards/create-task! {:repo-path repo :title "t"}))]
    (at-minute 0 #(boards/take-task! {:task-id (:id task) :worker-name "alice"}))
    (at-minute 50 #(boards/add-note! {:task-id (:id task) :author "lead" :content "status?\nmore"}))
    (at-minute 55 #(boards/update-task! (:id task) {:priority 3}))
    (is (= {:id (subs (:id task) 0 8)
            :title "t"
            :status "in_progress"
            :priority 3
            :worker "alice"
            :claimer-last-update-min 60
            :quiet true
            :updated-min 5
            :last-note-min 10
            :last-note "lead: status?"}
           (active-row repo 60 {} (:id task))))))

(deftest board-active-claimer-activity-test
  (are [action]
       (let [repo (str "/tmp/active-act-" (random-uuid))
             task (at-minute 0 #(boards/create-task! {:repo-path repo :title "t"}))]
         (at-minute 0 #(boards/take-task! {:task-id (:id task) :worker-name "alice"}))
         (at-minute 50 #(action (:id task)))
         (let [row (active-row repo 60 {} (:id task))]
           (and (= 10 (:claimer-last-update-min row))
                (nil? (:quiet row)))))
    ;; A note without author is attributed to (and counts for) the worker.
    #(boards/add-note! {:task-id % :content "progress"})
    #(boards/add-note! {:task-id % :author "alice" :content "progress"})
    #(boards/update-task! % {:checklist [{:item "unit" :done true}] :author "alice"})
    #(boards/update-task! % {:note "progress"})))

(deftest board-active-update-without-claimer-author-is-not-activity-test
  (let [repo "/tmp/active-not-act"
        task (at-minute 0 #(boards/create-task! {:repo-path repo :title "t"}))]
    (at-minute 0 #(boards/take-task! {:task-id (:id task) :worker-name "alice"}))
    (at-minute 50 #(boards/update-task! (:id task) {:checklist [{:item "unit"}]}))
    (at-minute 51 #(boards/update-task! (:id task) {:priority 1 :author "lead"}))
    (is (= 60 (:claimer-last-update-min (active-row repo 60 {} (:id task)))))))

(deftest board-active-quiet-min-test
  (let [repo "/tmp/active-quiet"
        task (at-minute 0 #(boards/create-task! {:repo-path repo :title "t"}))]
    (at-minute 0 #(boards/take-task! {:task-id (:id task) :worker-name "alice"}))
    (are [mins opts quiet] (= quiet (:quiet (active-row repo mins opts (:id task))))
      20 {}               nil
      21 {}               true
      21 {:quiet-min 30}  nil
      31 {:quiet-min 30}  true)
    (is (= 1 (:quiet (active-at repo 21 {}))))))

(deftest board-active-row-details-test
  (let [repo "/tmp/active-details"
        parent (at-minute 0 #(boards/create-task! {:repo-path repo :title "umbrella"}))
        dep (at-minute 0 #(boards/create-task! {:repo-path repo :title "dep"}))
        long-title (apply str (repeat 100 "x"))
        task (at-minute 0 #(boards/create-task! {:repo-path repo :title long-title
                                                 :parent-id (:id parent)
                                                 :blocked-by [(:id dep)]
                                                 :assignee "alice"
                                                 :checklist ["unit" "live" "review"]
                                                 :add-commits ["aaaa1111" "bbbb2222" "cccc3333"]}))]
    (at-minute 1 #(boards/update-task! (:id task) {:checklist [{:item "unit" :done true}]}))
    (let [row (active-row repo 5 {} (:id task))]
      (is (= 80 (count (:title row))))
      (is (= {:assignee "alice"
              :commits 3
              :last-commits ["bbbb2222" "cccc3333"]
              :checklist "1/3"
              :checklist-open ["live" "review"]
              :parent (subs (:id parent) 0 8)
              :blocked true
              :blocked-by [(subs (:id dep) 0 8)]}
             (select-keys row [:assignee :commits :last-commits :checklist :checklist-open
                               :parent :blocked :blocked-by :worker]))))))

(deftest board-active-fields-test
  (let [repo "/tmp/active-fields"
        task (at-minute 0 #(boards/create-task! {:repo-path repo :title "t"}))]
    (is (= [{:id (subs (:id task) 0 8) :status "pending"}]
           (:tasks (active-at repo 1 {:fields ["status"]}))))
    (is (thrown-with-msg? js/Error #"Unknown fields: bogus"
                          (active-at repo 1 {:fields ["bogus"]})))))

(deftest board-active-totals-test
  (let [repo "/tmp/active-totals"
        a (at-minute 0 #(boards/create-task! {:repo-path repo :title "a"}))]
    (at-minute 0 #(boards/create-task! {:repo-path repo :title "b"}))
    (at-minute 0 #(boards/create-task! {:repo-path repo :title "c"}))
    (at-minute 0 #(boards/update-task! (:id a) {:status "done"}))
    (is (= "pending 2 | done 1" (:totals (active-at repo 100 {}))))))

(deftest board-active-validates-params-test
  (let [repo "/tmp/active-validate"]
    (boards/create-task! {:repo-path repo :title "t"})
    (are [opts re] (thrown-with-msg? js/Error re (active-at repo 0 opts))
      {:since-min -1}   #"since_min"
      {:since-min 1.5}  #"since_min"
      {:quiet-min "x"}  #"quiet_min"
      {:limit 0}        #"limit")))

(deftest board-active-last-release-test
  (are [release reason]
       (let [repo (str "/tmp/active-release-" (random-uuid))
             task (at-minute 0 #(boards/create-task! {:repo-path repo :title "t"}))]
         (at-minute 0 #(boards/take-task! {:task-id (:id task) :worker-name "alice"
                                           :status "pending" :move-to "pending"}))
         (at-minute 10 #(release (:id task)))
         (= {:worker "alice" :reason reason :min 5}
            (:last-release (active-row repo 15 {} (:id task)))))
    #(boards/update-task! % {:status "in_review"})        "released_by_status_change"
    #(boards/release-task! % {:worker-name "alice"})      "released"
    #(boards/update-task! % {:release true})              "released"))

(deftest board-active-last-release-only-when-unclaimed-test
  (let [repo "/tmp/active-release-claimed"
        task (at-minute 0 #(boards/create-task! {:repo-path repo :title "t"}))]
    (at-minute 0 #(boards/take-task! {:task-id (:id task) :worker-name "alice"}))
    (at-minute 1 #(boards/update-task! (:id task) {:status "in_review"}))
    (at-minute 2 #(boards/take-task! {:task-id (:id task) :worker-name "rev"
                                      :status "in_review" :move-to "in_review"}))
    (is (nil? (:last-release (active-row repo 3 {} (:id task)))))))

(deftest claim-events-record-takeover-test
  (let [repo "/tmp/claim-events"
        task (at-minute 0 #(boards/create-task! {:repo-path repo :title "t"}))]
    (with-redefs [config/claim-lease-hours (constantly 1)]
      (at-minute 0 #(boards/take-task! {:task-id (:id task) :worker-name "alice"}))
      (at-minute 120 #(boards/take-task! {:task-id (:id task) :worker-name "bob"
                                          :status "in_progress" :move-to "in_progress"})))
    (is (= [{:worker-name "alice" :event "claimed" :created-at (iso-at 0)}
            {:worker-name "alice" :event "taken_over" :created-at (iso-at 120)}
            {:worker-name "bob" :event "claimed" :created-at (iso-at 120)}]
           (mapv #(select-keys % [:worker-name :event :created-at])
                 (boards/list-task-claim-events (:id task)))))))

;; ============================================================================
;; Board columns (statuses)
;; ============================================================================

(defn- fresh-board []
  (boards/get-or-create-board! (str "/tmp/columns-" (random-uuid))))

(deftest add-board-status-test
  (are [opts expected]
       (let [board (fresh-board)]
         (= expected
            (:statuses (boards/add-board-status! (:id board) "qa" opts))))
    {}                 (conj db/default-board-statuses "qa")
    {:after "testing"} ["pending" "needs_owner" "planning" "plan_review" "ready"
                        "in_progress" "testing" "qa" "in_review" "done" "rejected"]
    {:after "rejected"} (conj db/default-board-statuses "qa")))

(deftest add-board-status-persists-test
  (let [board (fresh-board)]
    (boards/add-board-status! (:id board) "qa" {:after "testing"})
    (is (= "qa" (nth (:statuses (boards/get-board (:id board))) 7)))))

(deftest add-board-status-allows-tasks-in-new-column-test
  (let [board (fresh-board)
        task (boards/create-task! {:repo-path (:repo-path board) :title "t"})]
    (boards/add-board-status! (:id board) "qa" {})
    (is (= "qa" (:status (boards/update-task! (:id task) {:status "qa"}))))))

(deftest add-board-status-rejects-test
  (are [status opts re]
       (thrown-with-msg? js/Error re
                         (boards/add-board-status! (:id (fresh-board)) status opts))
    "testing" {}            #"already exists"
    "blocked" {}            #"computed"
    ""        {}            #"lowercase"
    "QA"      {}            #"lowercase"
    "has space" {}          #"lowercase"
    "qa"      {:after "nope"} #"Unknown status 'nope'"))

(deftest add-board-status-unknown-board-test
  (is (thrown-with-msg? js/Error #"Board not found"
                        (boards/add-board-status! "no-such-board" "qa" {}))))

(deftest remove-board-status-test
  (let [board (fresh-board)
        updated (boards/remove-board-status! (:id board) "needs_owner" {})]
    (is (= (vec (remove #{"needs_owner"} db/default-board-statuses))
           (:statuses updated)
           (:statuses (boards/get-board (:id board)))))))

(deftest remove-board-status-rejects-test
  (are [status opts re]
       (thrown-with-msg? js/Error re
                         (boards/remove-board-status! (:id (fresh-board)) status opts))
    "nope"    {}                     #"Unknown status 'nope'"
    "pending" {}                     #"new tasks start in"
    "testing" {:move-to "testing"}   #"cannot be the removed status"
    "testing" {:move-to "nope"}      #"Unknown status 'nope'"))

(deftest remove-board-status-with-tasks-requires-move-to-test
  (let [board (fresh-board)
        task (boards/create-task! {:repo-path (:repo-path board) :title "t"})]
    (boards/update-task! (:id task) {:status "testing"})
    (is (thrown-with-msg? js/Error #"1 task.*move_to"
                          (boards/remove-board-status! (:id board) "testing" {})))
    (is (some #{"testing"} (:statuses (boards/get-board (:id board)))))))

(deftest remove-board-status-moves-tasks-test
  (let [board (fresh-board)
        repo (:repo-path board)
        moved (boards/create-task! {:repo-path repo :title "moved" :assignee "alice"})
        untouched (boards/create-task! {:repo-path repo :title "untouched"})]
    (boards/update-task! (:id moved) {:status "testing"})
    (boards/take-task! {:task-id (:id moved) :worker-name "alice"
                        :status "testing" :move-to "testing"})
    (boards/remove-board-status! (:id board) "testing" {:move-to "in_review"})
    (is (= {:status "in_review" :worker-name nil :assignee "alice"}
           (select-keys (boards/get-task (:id moved)) [:status :worker-name :assignee])))
    (is (= "pending" (:status (boards/get-task (:id untouched)))))
    (is (not (some #{"testing"} (:statuses (boards/get-board (:id board))))))))

(deftest task-mutations-notify-board-waiters-test
  (let [repo "/tmp/notify"
        board-id (:id (boards/get-or-create-board! repo))
        notified (atom [])
        task-id (atom nil)
        steps [["create" #(reset! task-id (:id (boards/create-task! {:repo-path repo :title "t"})))]
               ["take" #(boards/take-task! {:task-id @task-id :worker-name "w"})]
               ["note" #(boards/add-note! {:task-id @task-id :author "w" :content "n"})]
               ["update" #(boards/update-task! @task-id {:status "in_review"})]
               ["release" #(boards/release-task! @task-id {})]]]
    (with-redefs [boards/notify-board-changed! #(swap! notified conj %)]
      (is (= (into {} (map (fn [[k _]] [k [board-id]]) steps))
             (into {} (map (fn [[k f]] (reset! notified []) (f) [k @notified]) steps)))))))
