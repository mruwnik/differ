(ns differ.mcp
  "MCP (Model Context Protocol) JSON-RPC handler over HTTP."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.edn :as edn]
            [differ.sessions :as sessions]
            [differ.db :as db]
            [differ.git :as git]
            [differ.backend.protocol :as proto]
            [differ.boards :as boards]
            [differ.config :as config]
            [differ.sse :as sse]
            [differ.util :as util]
            [differ.schema :as schema]
            [differ.oauth :as oauth]
            [differ.event-stream :as event-stream]
            [differ.github-events :as github-events]
            [differ.session-events :as session-events]
            [differ.gdocs.core :as gdocs]
            [clojure.string :as str]))

;; MCP Protocol version
(def protocol-version "2024-11-05")

;; Server info
(def server-info
  {:name "differ"
   :version "0.1.0"})

;; Shared input schema for get_upstream / get_downstream — extracted so a
;; third traversal tool (if it lands) can reuse it without drifting.
(def ^:private dep-graph-input-schema
  {:type "object"
   :properties {:task_id {:type "string"
                          :description "Task ID (or unique prefix) to traverse from"}
                :depth {:type "integer"
                        :description "Max hops to traverse (omit for full transitive closure, 1 for direct only). The boards layer rejects negative values; the MCP schema itself does not enforce a minimum."}
                :fields {:type "array"
                         :items {:type "string"}
                         :uniqueItems true
                         :description "Fields to include per task (in addition to id and depth). Default: [\"title\", \"status\", \"blocked_by\"]. Allowed: id, board_id, title, description, status, worker_name, worker_id, assignee, persist, priority, tags, blocked_by, created_at, updated_at, checklist, checklist_complete, commits, parent_id, children."}}
   :required ["task_id"]})

;; Tool definitions
(def tools
  [{:name "list_sessions"
    :description "List all active review sessions, optionally filtered by project."
    :inputSchema {:type "object"
                  :properties {:project {:type "string"
                                         :description "Filter by project (optional)"}}}}

   {:name "get_or_create_session"
    :description "Get or create a review session for a project/branch. Call once at agent start."
    :inputSchema {:type "object"
                  :properties {:repo_path {:type "string"
                                           :description "Absolute path to the project directory (required)"}
                               :github_pr {:type "string"
                                           :description "GitHub PR URL (e.g., 'https://github.com/owner/repo/pull/123')"}
                               :project {:type "string"
                                         :description "Remote URL or repo directory name (auto-detected if omitted)"}
                               :branch {:type "string"
                                        :description "Branch name (auto-detected if omitted)"}
                               :target_branch {:type "string"
                                               :description "Branch to diff against (default: main/master)"}}}}

   {:name "register_files"
    :description "Register files the agent created or modified. Adds to review set."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :paths {:type "array"
                                       :items {:type "string"}}
                               :agent_id {:type "string"}}
                  :required ["session_id" "paths" "agent_id"]}}

   {:name "unregister_files"
    :description "Remove files from the review set."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :paths {:type "array"
                                       :items {:type "string"}}
                               :agent_id {:type "string"}}
                  :required ["session_id" "paths" "agent_id"]}}

   {:name "get_review_state"
    :description "Get current session state including files, all comments, and (for GitHub PRs) conversation: PR-level comments and submitted review bodies/states."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}}
                  :required ["session_id"]}}

   {:name "get_pending_feedback"
    :description "Get unresolved comments, PR conversation (GitHub: top-level comments and submitted reviews with body and state), and CI status. Returns {comments: [...], conversation: [{id, kind, state?, text, author, created_at}], ci: {state, checks, checks_unavailable?}}. checks_unavailable says why checks is empty when the token may only see the overall state."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :since {:type "string"
                                       :description "ISO datetime - only comments and conversation items after this"}}
                  :required ["session_id"]}}

   {:name "add_comment"
    :description "Add a new comment or reply to provide context or respond to feedback."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :file {:type "string"}
                               :line {:type "integer"}
                               :text {:type "string"}
                               :author {:type "string"}
                               :model {:type "string"
                                       :description "AI model name (e.g., 'Claude Opus 4.5')"}
                               :parent_id {:type "string"
                                           :description "If replying to a comment"}}
                  :required ["session_id" "text" "author"]}}

   {:name "resolve_comment"
    :description "Mark a comment thread as resolved/addressed."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :comment_id {:type "string"}
                               :author {:type "string"}}
                  :required ["session_id" "comment_id" "author"]}}

   {:name "unresolve_comment"
    :description "Reopen a previously resolved comment thread."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :comment_id {:type "string"}
                               :author {:type "string"}}
                  :required ["session_id" "comment_id" "author"]}}

   {:name "submit_review"
    :description "Finish your review with an optional summary comment, optionally approving the PR."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :body {:type "string"
                                      :description "Optional review summary comment"}
                               :event {:type "string"
                                       :enum ["COMMENT" "APPROVE"]
                                       :description "COMMENT (default) or APPROVE. APPROVE only works on GitHub PRs in repos listed in the server's :approve-whitelist. It is refused while you have a pending review, so after inline comments submit COMMENT first, then APPROVE"}
                               :commit_sha {:type "string"
                                            :description "Required for APPROVE: the full SHA of the head commit you reviewed. Refused if the PR head has moved since"}
                               :author {:type "string"}
                               :model {:type "string"
                                       :description "AI model name (e.g., 'Claude Opus 4.5')"}}
                  :required ["session_id"]}}

   {:name "get_session_diff"
    :description "Get the diff content for a session. Returns parsed hunks with file paths, line numbers, and changes."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :file {:type "string"
                                      :description "Optional - get diff for specific file only"}
                               :from {:type "integer"
                                      :description "Start line (1-indexed, inclusive)"}
                               :to {:type "integer"
                                    :description "End line (inclusive)"}}
                  :required ["session_id"]}}

   {:name "get_file_versions"
    :description "Get the original and modified versions of a file for side-by-side comparison."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :file {:type "string"
                                      :description "Path to the file relative to repo root"}
                               :from {:type "integer"
                                      :description "Start line (1-indexed, inclusive)"}
                               :to {:type "integer"
                                    :description "End line (inclusive)"}}
                  :required ["session_id" "file"]}}

   {:name "get_context"
    :description "Get session context. Local: path, branch. GitHub: PR title, author, state, etc."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}}
                  :required ["session_id"]}}

   {:name "list_directory"
    :description "List directory contents at a ref."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :ref {:type "string"
                                     :description "Ref: branch/SHA/'base'/'head'/nil for working tree"}
                               :path {:type "string"
                                      :description "Directory path (empty for root)"}}
                  :required ["session_id"]}}

   {:name "get_file_content"
    :description "Get file content at a ref, optionally a specific line range."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :ref {:type "string"
                                     :description "Ref: branch/SHA/'base'/'head'/nil for working tree"}
                               :file {:type "string"}
                               :from {:type "integer"
                                      :description "Start line (1-indexed, inclusive)"}
                               :to {:type "integer"
                                    :description "End line (inclusive)"}}
                  :required ["session_id" "file"]}}

   {:name "get_history"
    :description "Get commit/change history for the session."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"}
                               :path {:type "string"
                                      :description "Filter to commits touching path"}
                               :limit {:type "integer"
                                       :description "Max entries (default 50)"}}
                  :required ["session_id"]}}

   {:name "request_review"
    :description "Request external review of changes. Pushes branch and makes changes reviewable. For local sessions, creates a GitHub PR. For GitHub sessions, optionally pushes local commits (if repo_path provided) and returns existing PR info. Returns a review session ID for collaborative review."
    :inputSchema {:type "object"
                  :properties {:session_id {:type "string"
                                            :description "Session ID for the review"}
                               :repo_path {:type "string"
                                           :description "Local repo path (optional; enables pushing local commits for GitHub sessions)"}
                               :title {:type "string"
                                       :description "PR title (defaults to last commit message, local sessions only)"}
                               :body {:type "string"
                                      :description "PR description/body (local sessions only)"}
                               :draft {:type "boolean"
                                       :description "Create as draft PR (default: false, local sessions only)"}}
                  :required ["session_id"]}}

   {:name "create_task"
    :description "Create a task on a repo's kanban board. Auto-creates the board if needed, but only for an absolute repo path."
    :inputSchema {:type "object"
                  :properties {:repo_path {:type "string"
                                           :description "Absolute path to the repo directory"}
                               :title {:type "string"
                                       :description "Task title"}
                               :description {:type "string"
                                             :description "Task description (optional)"}
                               :blocked_by {:type "array"
                                            :items {:type "string"}
                                            :description "Array of task IDs (or unique prefixes) this task depends on (optional)"}
                               :priority {:type "integer"
                                          :description "Priority: higher = more urgent. Default 0; negative = low. take_task auto-assign picks highest priority first, then oldest."}
                               :tags {:type "array"
                                      :items {:type "string"}
                                      :description "Tags/labels (optional). Normalized: trimmed, lowercased, deduped."}
                               :assignee {:type "string"
                                          :description "Agent name this task is reserved for (optional). Only a take_task with this worker_name can claim it, until that worker moves it to another status."}
                               :checklist {:type "array"
                                           :items {:type "string"}
                                           :description "Ordered verification items still owed (optional), all starting unticked. For code tasks use e.g. [\"unit\", \"integration\", \"live\", \"review\"]. Tick items via update_task only with results, not plans."}
                               :add_commits {:type "array"
                                             :items {:type "string"}
                                             :description "Commit hashes (4-40 hex chars, short or full) related to this task (optional). Normalized: trimmed, lowercased, deduped."}
                               :parent_id {:type "string"
                                           :description "Umbrella/parent task ID on the same board (optional). Grouping only: unlike blocked_by it never blocks claiming."}}
                  :required ["repo_path" "title"]}}

   {:name "list_tasks"
    :description "List tasks on a repo's kanban board, most urgent first. By default hides done/rejected tasks. Returns {tasks, total} where total is the match count before `limit`. Full tasks are large: for a board overview pass `fields` (e.g. [\"title\",\"status\",\"priority\"]) and narrow with status/tags/min_priority/updated_since/search/limit, then get_task for detail. include_notes is expensive (every note of every task) - avoid it on whole-board listings."
    :inputSchema {:type "object"
                  :properties {:repo_path {:type "string"
                                           :description "Absolute path to the repo directory"}
                               :status {:type "array"
                                        :items {:type "string"}
                                        :description "Filter by status (e.g. [\"pending\", \"in_progress\"])"}
                               :worker_id {:type "string"
                                           :description "Filter by worker ID"}
                               :assignee {:type "string"
                                          :description "Filter by assigned agent name"}
                               :tags {:type "array"
                                      :items {:type "string"}
                                      :description "Only tasks having ANY of these tags"}
                               :stale {:type "boolean"
                                       :description "Only tasks whose claim lease has lapsed (worker set but no activity for the lease period; see take_task)"}
                               :commit {:type "string"
                                        :description "Only tasks with a commit matching this hash (short and full hashes match each other by prefix)"}
                               :parent_id {:type "string"
                                           :description "Only children of this parent task"}
                               :include_notes {:type "boolean"
                                               :description "Include notes on each task"}
                               :show_done {:type "boolean"
                                           :description "Include done/rejected tasks"}
                               :min_priority {:type "integer"
                                              :description "Only tasks with priority >= this"}
                               :updated_since {:type "string"
                                               :description "Only tasks updated at or after this ISO-8601 timestamp (e.g. \"2026-01-31T09:00:00Z\", or a date \"2026-01-31\" = midnight UTC). Times must carry Z or an offset."}
                               :search {:type "string"
                                        :description "Case-insensitive substring match on title"}
                               :fields {:type "array"
                                        :items {:type "string"}
                                        :description (str "Project each task to these fields (id always included). Allowed: "
                                                          (str/join ", " (sort (map #(str/replace (name %) "-" "_")
                                                                                    boards/list-task-fields)))
                                                          ". status/blocked_by reflect unresolved deps. \"notes\" fetches notes.")}
                               :limit {:type "integer"
                                       :minimum 1
                                       :description "Return at most this many tasks (after ordering); compare with total to see if truncated"}}
                  :required ["repo_path"]}}

   {:name "take_task"
    :description (str "Atomically claim a task from a queue. Pulls from the `status` queue (default: pending) and moves the task to `move_to` (default: in_progress), assigning you as worker. If task_id is omitted, auto-assigns the highest-priority (then oldest) unclaimed, unblocked task in the queue that is unassigned or assigned to you, optionally restricted to tasks having any of `tags`. Tasks assigned to another agent cannot be claimed. Changing a task's status via update_task releases the worker (and clears the assignee if the assignee held the claim, whoever moves it), so each lifecycle phase (planning, plan_review checking, implementation, review) is claimed separately. To claim in place (e.g. reviewing a plan without moving it), set move_to to the same status as the queue, and call release_task (or update_task with release=true) when finished so the card is not left locked. "
                      "Your claim lapses after " (config/claim-lease-hours) " idle hours (no add_note, update_task or take_task on the task); add_note or update_task keep it alive. "
                      "Lapsed claims count as unclaimed: another worker may take the task over (a takeover note is recorded), and the task reports claim_stale. Returns {task: <full details>}, or {status: \"empty\", queue} when auto-assign finds nothing (not an error). Pass wait_ms to block until a task arrives instead of polling.")
    :inputSchema {:type "object"
                  :properties {:task_id {:type "string"
                                         :description "Task ID or unique prefix to claim (optional - omit to auto-assign next available task)"}
                               :repo_path {:type "string"
                                           :description "Repo path to find board (required when task_id is omitted)"}
                               :status {:type "string"
                                        :description "Queue to pull from (default: pending). Must be one of the board's statuses."}
                               :move_to {:type "string"
                                         :description "Status set on claim (default: in_progress). Must be one of the board's statuses."}
                               :worker_name {:type "string"
                                             :description "Display name of the worker"}
                               :worker_id {:type "string"
                                           :description "Unique worker identifier (optional)"}
                               :note {:type "string"
                                      :description "Optional note to add when claiming"}
                               :tags {:type "array"
                                      :items {:type "string"}
                                      :description "Auto-assign only: restrict to tasks having ANY of these tags (e.g. a worker specialised in [\"security\"]). Ignored when task_id is given."}
                               :wait_ms {:type "integer"
                                         :minimum 0
                                         :description "Auto-assign only: if the queue is empty, block up to this many ms for a claimable task (capped at 50000) before returning status \"empty\". Default 0."}}
                  :required ["worker_name"]}}

   {:name "update_task"
    :description "Update a task's status, title, description, persist flag, priority, tags, assignee, checklist, commits, parent, or dependencies. Status is validated against the board's allowed statuses (default lifecycle: pending, needs_owner, planning, plan_review, ready, in_progress, testing, in_review, done, rejected). Changing status releases the task's worker so the next phase can be claimed with take_task; if the worker was also the assignee, the assignee is cleared too (unless one is passed), whoever makes the move, so anyone can claim the next phase. 'blocked' is a computed status based on dependencies. The returned task carries its `checklist` and `checklist_complete`; moving to done with unticked checklist items is allowed but the response includes a `warning` naming them."
    :inputSchema {:type "object"
                  :properties {:task_id {:type "string"
                                         :description "Task ID (or unique prefix) to update"}
                               :status {:type "string"
                                        :description "New status"}
                               :title {:type "string"
                                       :description "New title"}
                               :description {:type "string"
                                             :description "New description"}
                               :persist {:type "boolean"
                                         :description "Whether task persists across board resets"}
                               :blocked_by {:type "array"
                                            :items {:type "string"}
                                            :description "Array of task IDs (or unique prefixes) this task depends on"}
                               :priority {:type "integer"
                                          :description "Priority: higher = more urgent. Default 0; negative = low. take_task auto-assign picks highest priority first, then oldest."}
                               :tags {:type "array"
                                      :items {:type "string"}
                                      :description "Replace all tags with these ([] clears them)"}
                               :assignee {:type "string"
                                          :description "Reserve the task for this agent name (\"\" clears). Kept across status changes, except when the assignee holds the claim at the time (whoever moves the task)."}
                               :checklist {:type "array"
                                           :items {:type "object"
                                                   :properties {:item {:type "string"}
                                                                :done {:type "boolean"}}
                                                   :required ["item"]}
                                           :description "Merge into the verification checklist: existing items get `done` set (omit `done` to leave it), new items are appended (conventional for code tasks: unit, integration, live, review). Tick an item only with results, not plans — record the evidence in `note`."}
                               :remove_checklist_items {:type "array"
                                                        :items {:type "string"}
                                                        :description "Checklist item names to remove (applied before `checklist`)"}
                               :add_commits {:type "array"
                                             :items {:type "string"}
                                             :description "Commit hashes (4-40 hex chars) to append; already-present ones are ignored"}
                               :remove_commits {:type "array"
                                                :items {:type "string"}
                                                :description "Commit hashes to remove (exact match after normalization; applied before add_commits)"}
                               :parent_id {:type "string"
                                           :description "Set the umbrella/parent task (\"\" clears). Must be on the same board and must not create a cycle. Grouping only; never blocks claiming."}
                               :release {:type "boolean"
                                         :description "Release your claim without changing status (for in-place claims, e.g. testers/reviewers who must not move the card). Status changes always release."}
                               :note {:type "string"
                                      :description "Optional note to add with the update"}
                               :author {:type "string"
                                        :description "Author of the note (default: the task's current worker). When you hold the claim, an update counts as your activity for board_active only if it carries a note or author = your worker name."}}
                  :required ["task_id"]}}

   {:name "get_upstream"
    :description "Get tasks that the given task transitively depends on (ancestors in the blocked_by graph). Use to review what assumptions or prerequisites underpin a task. Returns tasks in BFS order, each annotated with `depth` (hops from the origin). Cycle-safe: if the task reaches itself through a cycle (or self-loop), the task appears in its own ancestor set at the hop it was rediscovered — so `task_id in ancestors(task_id)` is a valid cycle check. Returns [] for unknown task IDs. The `blocked_by` field on each returned task reflects *currently-unresolved* dependencies (deps whose status is not 'done') — not the raw graph edges. Traversal crosses board boundaries: dependencies may point to tasks on other boards, and results can include tasks from multiple boards. No result cap: calling with no `depth` on a highly-connected task can return many tasks — pass an explicit `depth` to bound the traversal when the ancestor closure may be large."
    :inputSchema dep-graph-input-schema}

   {:name "get_downstream"
    :description "Get tasks that transitively depend on the given task (descendants in the blocked_by graph). Use to find what needs revisiting if this task is refuted, rejected, or re-scoped. Returns tasks in BFS order, each annotated with `depth` (hops from the origin). Cycle-safe: if the task reaches itself through a cycle (or self-loop), the task appears in its own descendant set at the hop it was rediscovered. Returns [] for unknown task IDs. The `blocked_by` field on each returned task reflects *currently-unresolved* dependencies (deps whose status is not 'done') — not the raw graph edges. Traversal crosses board boundaries: dependencies may link tasks on different boards, and results can include tasks from multiple boards. No result cap: calling with no `depth` on a highly-connected task can return many tasks — pass an explicit `depth` to bound the traversal when the descendant closure may be large."
    :inputSchema dep-graph-input-schema}

   {:name "add_note"
    :description "Add a note to a task without changing its state."
    :inputSchema {:type "object"
                  :properties {:task_id {:type "string"
                                         :description "Task ID (or unique prefix) to add note to"}
                               :author {:type "string"
                                        :description "Note author (default: the task's current worker)"}
                               :content {:type "string"
                                         :description "Note content"}}
                  :required ["task_id" "content"]}}

   {:name "release_task"
    :description "Release your claim on a task without changing its status. Use this when you claimed in place (take_task with move_to equal to status, e.g. live testers and reviewers) and are finished, so the next agent can claim the card instead of waiting for the lease to lapse. Equivalent to update_task with release=true."
    :inputSchema {:type "object"
                  :properties {:task_id {:type "string"
                                         :description "Task ID (or unique prefix) to release"}
                               :worker_name {:type "string"
                                             :description "Your worker name; if given, the release fails when someone else holds the claim"}
                               :note {:type "string"
                                      :description "Optional note to add (e.g. your results)"}
                               :author {:type "string"
                                        :description "Note author (default: worker_name, else the releasing worker)"}}
                  :required ["task_id"]}}

   {:name "add_board_column"
    :description "Add a status column to a repo's kanban board (creating the board if needed, but only for an absolute repo path). Statuses are lowercase snake_case ids, e.g. 'qa'; 'blocked' is reserved (computed from dependencies). Column order matters: board_stats classifies moves as advanced/reverted by it. Returns the board with its updated `statuses`."
    :inputSchema {:type "object"
                  :properties {:repo_path {:type "string"
                                           :description "Absolute path to the repo directory"}
                               :status {:type "string"
                                        :description "New status id (lowercase letters, digits, underscores)"}
                               :after {:type "string"
                                       :description "Existing status to insert the new column after (default: append at the end)"}}
                  :required ["repo_path" "status"]}}

   {:name "remove_board_column"
    :description "Remove a status column from a repo's kanban board. If tasks are in it, pass move_to to move them to another status first (this releases their claims, like any status change); otherwise the call fails. 'pending' can't be removed since new tasks start there. Returns the board with its updated `statuses`."
    :inputSchema {:type "object"
                  :properties {:repo_path {:type "string"
                                           :description "Absolute path to the repo directory"}
                               :status {:type "string"
                                        :description "Status column to remove"}
                               :move_to {:type "string"
                                         :description "Status to move the column's tasks to (required when it has tasks)"}}
                  :required ["repo_path" "status"]}}

   {:name "board_stats"
    :description "Throughput statistics for a repo's kanban board over a trailing window ending now, from the task status-transition log. Returns per-bucket counts (every bucket present, even with zero activity), window totals, rates per hour, and the median minutes from a task's first in_progress to done for tasks finished in the window. Transition kinds: created, advanced (later in the board's status order), done, reverted (earlier in the order), rejected, reopened (out of done/rejected). History only exists from when status logging was deployed; earlier activity is not counted."
    :inputSchema {:type "object"
                  :properties {:repo_path {:type "string"
                                           :description "Absolute path to the repo directory"}
                               :hours {:type "integer"
                                       :description "Window length in hours, 1-720 (default 24)"}
                               :bucket_minutes {:type "integer"
                                                :description "Bucket size in minutes; must divide the window evenly, at most 1440 buckets (default 60)"}}
                  :required ["repo_path"]}}

   {:name "board_active"
    :description (str "Compact 'who is working on what' view of a repo's kanban board, for a lead coordinating many agents. Lists cards that are claimed, or that changed in the last `since_min` minutes, one small row each (empty/false fields are omitted): "
                      "id (8-char prefix), title (truncated), status (stored; blocking is reported separately), priority, worker, assignee, "
                      "claimer_last_update_min (minutes since the claimer itself acted: claimed, wrote a note under its name, or updated with author = its name; unlike updated_at, others touching the card don't reset it), "
                      "quiet (claimed and claimer_last_update_min > quiet_min: the card to chase), claim_stale (lease lapsed), updated_min, last_note_min, last_note (\"author: first line\"), "
                      "commits (count), last_commits (last 2), checklist (\"done/total\"), checklist_open (unticked items), parent, blocked + blocked_by, "
                      "and on unclaimed cards last_release {worker, reason: released | released_by_status_change, min} to tell a finished worker from a lapsed claim. "
                      "Quiet cards sort first. Returns {totals: \"status n | ...\" for the whole board, total, quiet (counts before limit), tasks}.")
    :inputSchema {:type "object"
                  :properties {:repo_path {:type "string"
                                           :description "Absolute path to the repo directory"}
                               :since_min {:type "integer"
                                           :minimum 0
                                           :description "Also list unclaimed cards changed within this many minutes (default 30)"}
                               :quiet_min {:type "integer"
                                           :minimum 0
                                           :description "A claimed card is quiet when its claimer has not acted for more than this many minutes (default 20)"}
                               :status {:type "array"
                                        :items {:type "string"}
                                        :description "Only cards in these statuses"}
                               :limit {:type "integer"
                                       :minimum 1
                                       :description "Return at most this many rows; compare with total"}
                               :fields {:type "array"
                                        :items {:type "string"}
                                        :description (str "Trim each row to these fields (id always included). Allowed: "
                                                          (str/join ", " (sort (map #(str/replace (name %) "-" "_")
                                                                                    boards/active-row-fields))))}}
                  :required ["repo_path"]}}

   {:name "random_name"
    :description "Choose a random name from SF, fantasy, mythology, and D&D pantheons. Returns a name with source and note."
    :inputSchema {:type "object"
                  :properties {:source {:type "string"
                                        :description "Filter by source (e.g., 'Culture', 'Dune', 'Greek')"}
                               :category {:type "string"
                                          :description "Filter by category: sf, fantasy, mythology, or dnd"}}}}

   {:name "list_github_prs"
    :description "List open GitHub PRs for a repo, annotated with whether each already has a differ session. Use to discover PRs to review."
    :inputSchema {:type "object"
                  :properties {:project {:type "string"
                                         :description "Repository in 'owner/repo' format (required)"}
                               :state {:type "string"
                                       :description "PR state: 'open' (default), 'closed', or 'all'"}
                               :limit {:type "number"
                                       :description "Max PRs to return (default 30, max 100)"}}
                  :required ["project"]}}

   {:name "wait_for_event"
    :description "Block until new events arrive for a watched scope, then return them. One tool call covers a long idle stretch — agents use this instead of polling. Scope formats: 'github:owner/repo' for GitHub PR activity (pr-opened, pr-head-changed, pr-feedback-changed, pr-closed — starts an internal poller lazily and stops it after a grace period); 'session:<session-id>' for differ session events (comment-added, comment-resolved, comment-unresolved, files-registered, files-unregistered, review-submitted — push-based, no poller). Use since_seq to resume from a known point, timeout_ms=0 for a non-blocking peek. Owner and repo must match [A-Za-z0-9._-]+ — reserved prefixes (session:, github:) inside the project path are rejected. IMPORTANT: when a GitHub PR has an associated differ session, a single mutating call like add_comment will surface on BOTH scopes — immediately on session:<id> (as :comment-added) and within one poll interval on github:owner/repo (as :pr-feedback-changed, with a :summary like \"1 new comment\"). Two separate events, two scopes, same underlying change. Pick the scope that matches your latency requirement; do NOT subscribe to both expecting deduplication."
    :inputSchema {:type "object"
                  :properties {:scope      {:type "string"
                                            :description "Scope to watch: 'github:owner/repo' or 'session:<session-id>' (required)"}
                               :since_seq  {:type "integer"
                                            :description "Return events with seq > this. Default 0 (all buffered)."}
                               :timeout_ms {:type "integer"
                                            :description "Max ms to block. Default and maximum 50000 (larger values are clamped, to stay under MCP clients' request timeout); loop on timed_out to wait longer. 0 = peek (return immediately)."}
                               :max_events {:type "integer"
                                            :description "Max events to return in one call. Default 50, capped at 500."}}
                  :required ["scope"]}}

   ;; ---- Google Docs tools (service-account backed) ----
   ;; Read/write Google Docs as markdown. Auth uses a GCP service-account key
   ;; at $GDOCS_CREDS (default resources/gcp-creds.json). Every `doc`
   ;; argument accepts a bare document id or a full docs.google.com/.../d/<id>/
   ;; URL. Documents must already exist and be shared with the service account.
   {:name "gdocs_info"
    :description "Show a Google Doc's title and tab list (title, tabId, nesting, rough word count). Run this to discover the tabId/title to pass to gdocs_read / gdocs_write."
    :inputSchema {:type "object"
                  :properties {:doc {:type "string"
                                     :description "Document id or full docs.google.com URL"}}
                  :required ["doc"]}}

   {:name "gdocs_read"
    :description "Read a Google Doc as markdown. With `tab`, returns just that tab; otherwise returns the whole document (each tab prefixed by a heading). Mapping is lossy: headings, bullets, bold/italic/code, and tables are preserved; links, images, and colors are dropped."
    :inputSchema {:type "object"
                  :properties {:doc {:type "string"
                                     :description "Document id or full docs.google.com URL"}
                               :tab {:type "string"
                                     :description "Tab title or tabId (default: whole document). Matches exact tabId first, then case-insensitive title."}}
                  :required ["doc"]}}

   {:name "gdocs_write"
    :description "Render markdown into a Google Doc tab, replacing the tab's content (or appending with `append`). Supports headings (#..######), bullets (nested by indent), bold/italic/code, GitHub pipe tables, and horizontal rules. The service account cannot create documents or tabs — write into ones that already exist and are shared with it. Provide the markdown via `markdown` (inline) or `file` (path the server reads); `markdown` wins if both are given."
    :inputSchema {:type "object"
                  :properties {:doc {:type "string"
                                     :description "Document id or full docs.google.com URL"}
                               :tab {:type "string"
                                     :description "Tab title or tabId to write into (required)"}
                               :markdown {:type "string"
                                          :description "Markdown content to render into the tab"}
                               :file {:type "string"
                                      :description "Path to a markdown file the server reads (fallback when `markdown` is omitted)"}
                               :append {:type "boolean"
                                        :description "Append to the end of the tab instead of replacing (default: false)"}
                               :dry_run {:type "boolean"
                                         :description "Compute and preview the write (request count + rendered plain text) without sending anything (default: false)"}}
                  :required ["doc" "tab"]}}])

;; Error codes
(def parse-error -32700)
(def invalid-request -32600)
(def method-not-found -32601)
(def invalid-params -32602)
(def internal-error -32603)

;; Tool schema lookup
(def tools-by-name
  "Map of tool name -> tool definition for schema lookup."
  (into {} (map (fn [t] [(:name t) t]) tools)))

;; Names data (lazy-loaded from resources/names.edn)
(defonce ^:private names-cache (atom nil))

(defn- load-names []
  (or @names-cache
      (let [dir (path/dirname js/__dirname)
            names-path (path/join dir "resources" "names.edn")
            names (-> (fs/readFileSync names-path "utf8")
                      edn/read-string)]
        (reset! names-cache names)
        names)))

(def ^:private category-patterns
  {"sf"        ["culture" "dune" "earthsea" "hainish" "vinge" "ender"
                "vorkosigan" "contact" "murderbot" "ancillary" "memory called"
                "diamond age" "startide" "uplift" "windup" "three-body"
                "dark forest" "parable" "foundation" "robot" "2001"
                "neuromancer"]
   "fantasy"   ["tolkien" "silmarillion" "lord of the rings" "name of the wind"
                "wise man" "mistborn" "way of kings" "stormlight" "dresden"
                "american gods" "graveyard book" "stardust" "sandman"
                "locke lamora" "red sister" "gideon" "kushiel" "lightbringer"
                "thrones" "warbreaker" "elantris" "alloy" "edgedancer"
                "cosmere" "words of radiance" "rhythm of war"
                "wheel of time" "malazan" "discworld"
                "realm of the elderlings" "liveship"]
   "mythology" ["mythology" "kalevala" "sumerian" "babylonian" "greek"
                "roman" "polynesian" "aztec" "mayan" "zoroastrian" "persian"
                "akan" "yoruba" "fon" "slavic" "finnish" "hawaiian"
                "native american" "navajo" "lakota" "inuit" "algonquin"
                "ojibwe" "iroquois"]
   "dnd"       ["d&d"]})

;; Input validation

(defn- get-json-type
  "Return JSON schema type for a value."
  [v]
  (cond
    (nil? v) nil
    (string? v) "string"
    (boolean? v) "boolean"
    (int? v) "integer"
    (number? v) "number"
    (vector? v) "array"
    (sequential? v) "array"
    (map? v) "object"
    :else nil))

(defn- coerce-numeric-string
  "Some MCP clients send numeric arguments as JSON strings (e.g.
   `{\"line\": \"41\"}` instead of `{\"line\": 41}`). When the schema
   says we want an integer/number and we got a string that parses
   cleanly, coerce it. Returns the coerced value or the original.

   `clean` here means: optional sign, all digits, no whitespace, no
   junk after — and (for integer) no fractional part. We deliberately
   reject `\"3.14\"` as an integer rather than truncating, because the
   silent truncation would mask client bugs."
  [value expected-type]
  (cond
    (not (string? value))
    value

    (and (= expected-type "integer")
         (re-matches #"-?\d+" value))
    (let [n (js/parseInt value 10)]
      (if (js/Number.isNaN n) value n))

    (and (= expected-type "number")
         (re-matches #"-?\d+(\.\d+)?" value))
    (let [n (js/parseFloat value)]
      (if (js/Number.isNaN n) value n))

    :else
    value))

(defn- validate-type
  "Validate that a value matches the expected JSON schema type.
   Returns nil if valid, error message if invalid."
  [field-name value expected-type]
  (when-not (nil? value)
    (let [actual-type (get-json-type value)]
      ;; Allow integer where number is expected
      (when-not (or (= actual-type expected-type)
                    (and (= expected-type "number") (= actual-type "integer")))
        (str "Field '" field-name "' expected " expected-type " but got " (or actual-type (type value)))))))

(defn- schema-key->arg-key
  "Convert a schema field name (string or keyword with underscores) to an arg key (kebab-case keyword).
   Schema: :session_id or \"session_id\" -> Args: :session-id"
  [field]
  (let [field-str (if (keyword? field) (name field) field)]
    (keyword (util/snake->kebab field-str))))

(defn- coerce-args
  "Walk the args map and coerce numeric-string values for any field
   whose schema type is integer/number. Returns the (possibly updated)
   args map. No validation here — coercion only. Validation happens
   afterwards on the coerced map."
  [args properties]
  (reduce
   (fn [acc [field-name field-schema]]
     (let [field-kw (schema-key->arg-key field-name)
           expected-type (get field-schema :type)]
       (if (and (contains? acc field-kw)
                (#{"integer" "number"} expected-type))
         (update acc field-kw coerce-numeric-string expected-type)
         acc)))
   args
   properties))

(defn- validate-required-fields
  "Validate that all required fields are present and have correct types.
   Throws ex-info with :code :invalid-params on validation failure."
  [tool-name args schema]
  (let [required (get schema :required [])
        properties (get schema :properties {})]
    ;; Check required fields are present (required is a vector of strings)
    (doseq [field required]
      (let [field-kw (schema-key->arg-key field)
            value (get args field-kw)]
        (when (nil? value)
          (throw (ex-info (str "Missing required field: " field)
                          {:code invalid-params
                           :tool tool-name
                           :field field})))))
    ;; Check types for all provided fields (properties has keyword keys)
    (doseq [[field-name field-schema] properties]
      (let [field-kw (schema-key->arg-key field-name)
            value (get args field-kw)
            expected-type (get field-schema :type)
            ;; Use the original keyword name for error messages
            display-name (if (keyword? field-name) (name field-name) field-name)]
        (when-let [type-error (validate-type display-name value expected-type)]
          (throw (ex-info type-error
                          {:code invalid-params
                           :tool tool-name
                           :field display-name
                           :expected expected-type
                           :actual (get-json-type value)})))
        (when-let [allowed (:enum field-schema)]
          (when (and (some? value) (not (some #{value} allowed)))
            (throw (ex-info (str display-name " must be one of " (str/join ", " allowed))
                            {:code invalid-params
                             :tool tool-name
                             :field display-name}))))))))

(defn- validate-tool-args
  "Validate arguments for a tool call. Returns the (possibly coerced)
   args if valid, throws on error. Numeric-string coercion happens
   first so clients that send `{\"line\": \"41\"}` instead of
   `{\"line\": 41}` round-trip cleanly."
  [tool-name args]
  (if-let [tool (get tools-by-name tool-name)]
    (let [schema (:inputSchema tool)
          properties (get schema :properties {})
          coerced (coerce-args args properties)]
      (validate-required-fields tool-name coerced schema)
      coerced)
    ;; Unknown tool - let handle-tool :default handle it
    args))

;; JSON-RPC helpers

(defn- json-rpc-response [id result]
  {:jsonrpc "2.0"
   :id id
   :result result})

(defn- json-rpc-error [id code message & [data]]
  {:jsonrpc "2.0"
   :id id
   :error (cond-> {:code code :message message}
            data (assoc :data data))})

;; Helper to get backend for a session

(defn- get-backend
  "Get backend for a session. Returns Promise of {:backend} or {:error} or {:requires-auth}.
   Now async because GitHub sessions need to try tokens with fallback."
  [session-id]
  (if-let [session (db/get-session session-id)]
    (sessions/create-backend session)
    (js/Promise.resolve {:error "Session not found"})))

(defn- with-backend
  "Execute fn with backend for session. Handles auth requirements and errors.
   Returns Promise. The callback f can return a value or Promise."
  [session-id f]
  (-> (get-backend session-id)
      (.then (fn [result]
               (cond
                 (:error result)
                 (throw (ex-info (:error result) {:code invalid-params}))

                 (:requires-auth result)
                 {:requires-auth true
                  :auth-url (:auth-url result)
                  :message (:message result)}

                 (:requires-pat result)
                 {:requires-pat true
                  :message (:message result)
                  :settings-url (:settings-url result)}

                 :else
                 (f (:backend result)))))))

(defn- ensure-promise
  "Wrap value in a Promise if it isn't already one."
  [x]
  (if (instance? js/Promise x)
    x
    (js/Promise.resolve x)))

;; Tool handlers

(defmulti handle-tool (fn [tool-name _params] tool-name))

(defmethod handle-tool "list_sessions" [_ params]
  (let [sessions (sessions/list-sessions (:project params))]
    {:sessions (mapv (fn [s]
                       {:session-id (:id s)
                        :project (:project s)
                        :branch (:branch s)
                        :target-branch (:target-branch s)
                        :unresolved-count (:unresolved-count s)
                        :updated-at (:updated-at s)})
                     sessions)}))

(defn- format-session-result
  "Format a successful session creation result."
  [r]
  (let [session (:session r)]
    {:session-id (:id session)
     :session-type (:session-type session)
     :target-branch (:target-branch session)
     :repo-path (:repo-path session)
     :is-new (:is-new r)}))

(defn- format-auth-result
  "Format an auth-required or PAT-required result."
  [r]
  (cond
    (:requires-pat r)
    {:requires-pat true
     :message (:message r)
     :settings-url (:settings-url r)
     :github-pat-url (:github-pat-url r)}

    (:requires-auth r)
    {:requires-auth true
     :message (:message r)
     :auth-url (:auth-url r)}

    :else nil))

(defmethod handle-tool "get_or_create_session" [_ params]
  (let [result (sessions/get-or-create-session params)]
    ;; Handle promise (for GitHub) or plain value (for local)
    (if (instance? js/Promise result)
      (-> result
          (.then (fn [r]
                   (cond
                     ;; Check auth requirements BEFORE error - they may include
                     ;; an :error key for debugging but shouldn't throw
                     (or (:requires-auth r) (:requires-pat r))
                     (format-auth-result r)

                     (:error r)
                     (throw (ex-info (:error r) {:code invalid-params}))

                     :else
                     (format-session-result r)))))
      ;; Synchronous result
      (cond
        (or (:requires-auth result) (:requires-pat result))
        (format-auth-result result)

        (:error result)
        (throw (ex-info (:error result) {:code invalid-params}))

        :else
        (format-session-result result)))))

;; ---------------------------------------------------------------------------
;; Dual-bus emit ordering
;;
;; Every mutating handler publishes on TWO buses: SSE (for the browser UI)
;; and session-events (for `wait_for_event` MCP consumers). By convention
;; we always emit SSE first, then the session-event. This keeps the two
;; consumers in roughly the same temporal order: an agent that wakes on
;; a session-event is guaranteed the SSE bus has already been notified,
;; so any browser-side observer cannot race ahead of the agent.
;;
;; If you add a new mutating handler, keep the SSE call before the
;; session-events call. Do NOT flip the order.
;; ---------------------------------------------------------------------------

(defmethod handle-tool "register_files" [_ {:keys [session-id paths agent-id]}]
  (let [registered (sessions/register-files! session-id paths agent-id)]
    (sse/emit-files-changed! session-id registered)
    (session-events/emit-files-registered! session-id registered agent-id)
    {:registered registered}))

(defmethod handle-tool "unregister_files" [_ {:keys [session-id paths agent-id]}]
  (let [unregistered (sessions/unregister-files! session-id paths agent-id)]
    (sse/emit-files-changed! session-id unregistered)
    (session-events/emit-files-unregistered! session-id unregistered agent-id)
    {:unregistered unregistered}))

(defmethod handle-tool "get_review_state" [_ {:keys [session-id]}]
  (with-backend session-id
    (fn [backend]
      (let [session (db/get-session session-id)]
        ;; Fetch context, files, and comments via protocol
        (-> (js/Promise.all #js [(proto/get-context backend)
                                 (proto/get-changed-files backend)
                                 (proto/get-comments backend)
                                 (proto/get-conversation backend {})])
            (.then (fn [[ctx files comments conversation]]
                     (cond-> {:session-id session-id
                              :project (:project session)
                              :branch (or (:head-branch ctx) (:branch session))
                              :target-branch (or (:base-branch ctx) (:target-branch session))
                              :repo-path (:repo-path session)
                              :files (mapv :path files)
                              :comments comments
                              :conversation conversation
                              :unresolved-count (schema/count-unresolved-threads comments)}
                       ;; Include state/title for GitHub sessions
                       (:state ctx) (assoc :state (:state ctx))
                       (:title ctx) (assoc :title (:title ctx))))))))))

(defmethod handle-tool "get_pending_feedback" [_ {:keys [session-id since]}]
  (with-backend session-id
    (fn [backend]
      (-> (js/Promise.all
           #js [(ensure-promise (proto/get-pending-comments backend {:since since}))
                (ensure-promise (proto/get-conversation backend {:since since}))
                (ensure-promise (proto/get-ci-status backend))])
          (.then (fn [[comments conversation ci-status]]
                   {:comments comments :conversation conversation :ci ci-status}))))))

(defmethod handle-tool "add_comment" [_ {:keys [session-id] :as params}]
  (with-backend session-id
    (fn [backend]
      (-> (ensure-promise (proto/add-comment! backend params))
          (.then (fn [comment]
                   (sse/emit-comment-added! session-id comment)
                   (session-events/emit-comment-added! session-id comment)
                   {:comment-id (:id comment)}))))))

(defmethod handle-tool "resolve_comment" [_ {:keys [session-id comment-id author]}]
  (with-backend session-id
    (fn [backend]
      (-> (ensure-promise (proto/resolve-comment! backend comment-id author))
          (.then (fn [_]
                   (sse/emit-comment-resolved! session-id comment-id)
                   (session-events/emit-comment-resolved! session-id comment-id author)
                   {:success true}))))))

(defmethod handle-tool "unresolve_comment" [_ {:keys [session-id comment-id author]}]
  (with-backend session-id
    (fn [backend]
      (-> (ensure-promise (proto/unresolve-comment! backend comment-id author))
          (.then (fn [_]
                   (sse/emit-comment-unresolved! session-id comment-id)
                   (session-events/emit-comment-unresolved! session-id comment-id author)
                   {:success true}))))))

(defmethod handle-tool "submit_review" [_ {:keys [session-id body event commit-sha author model]}]
  (with-backend session-id
    (fn [backend]
      (-> (ensure-promise (proto/submit-review! backend {:body body :event event :commit-sha commit-sha
                                                         :author author :model model}))
          (.then (fn [result]
                   (session-events/emit-review-submitted! session-id author)
                   result))))))

(defmethod handle-tool "get_session_diff" [_ {:keys [session-id file from to]}]
  (with-backend session-id
    (fn [backend]
      (let [opts (when (or from to) {:from from :to to})
            diff-result (if file
                          (proto/get-file-diff backend file opts)
                          (proto/get-diff backend opts))]
        (-> (ensure-promise diff-result)
            (.then (fn [raw-diff]
                     (let [parsed (git/parse-diff-hunks raw-diff)]
                       {:session-id session-id
                        :files (if file
                                 (when parsed [file])
                                 (mapv :file-b parsed))
                        :diff parsed}))))))))

(defmethod handle-tool "get_file_versions" [_ {:keys [session-id file from to]}]
  (with-backend session-id
    (fn [backend]
      (let [opts (when (or from to) {:from from :to to})
            original (proto/get-file-content backend "base" file opts)
            modified (proto/get-file-content backend nil file opts)]
        (-> (js/Promise.all #js [(ensure-promise original) (ensure-promise modified)])
            (.then (fn [[orig mod]]
                     {:session-id session-id
                      :file file
                      :original orig
                      :modified mod
                      :is-new (nil? orig)
                      :is-deleted (nil? mod)})))))))

(defmethod handle-tool "get_context" [_ {:keys [session-id]}]
  (with-backend session-id
    (fn [backend]
      (proto/get-context backend))))

(defmethod handle-tool "list_directory" [_ {:keys [session-id ref path]}]
  (with-backend session-id
    (fn [backend]
      (-> (ensure-promise (proto/list-directory backend ref (or path "")))
          (.then (fn [entries] {:entries entries}))))))

(defmethod handle-tool "get_file_content" [_ {:keys [session-id ref file from to]}]
  (with-backend session-id
    (fn [backend]
      (let [opts (when (or from to) {:from from :to to})]
        (-> (ensure-promise (proto/get-file-content backend ref file opts))
            (.then (fn [content]
                     {:session-id session-id
                      :file file
                      :content content})))))))

(defmethod handle-tool "get_history" [_ {:keys [session-id path limit]}]
  (with-backend session-id
    (fn [backend]
      (let [opts (cond-> {}
                   path (assoc :path path)
                   limit (assoc :limit limit))]
        (-> (ensure-promise (proto/get-history backend opts))
            (.then (fn [entries] {:entries entries})))))))

(defmethod handle-tool "request_review" [_ {:keys [session-id repo-path title body draft]}]
  (if-let [session (db/get-session session-id)]
    (sessions/request-review! session {:repo-path repo-path :title title :body body :draft draft})
    (throw (ex-info "Session not found" {:code :invalid-params :session-id session-id}))))

;; Kanban board tool handlers

(defmethod handle-tool "create_task" [_ {:keys [repo-path title description blocked-by priority tags assignee checklist add-commits parent-id]}]
  (let [task (boards/create-task! {:repo-path repo-path :title title :description description
                                   :blocked-by blocked-by :priority priority :tags tags
                                   :assignee assignee :checklist checklist
                                   :add-commits add-commits :parent-id parent-id})]
    (sse/broadcast-all! :task-created {:task task :repo-path repo-path})
    {:task task}))

(defmethod handle-tool "list_tasks" [_ {:keys [repo-path status worker-id assignee tags stale commit parent-id include-notes show-done
                                               min-priority updated-since search fields limit]}]
  (if-let [board (boards/get-board-by-repo repo-path)]
    (boards/query-tasks (:id board)
                        {:status status :worker-id worker-id :assignee assignee :tags tags :stale stale
                         :commit commit :parent-id parent-id
                         :include-notes include-notes :show-done show-done
                         :min-priority min-priority :updated-since updated-since
                         :search search :fields fields :limit limit})
    {:tasks [] :total 0}))

(def ^:private max-wait-timeout-ms
  "Ceiling on wait_for_event's timeout. MCP clients (the TS SDK defaults to
   60s) abort requests that take longer, so longer waits are clamped and
   callers loop on timed_out."
  50000)

(defn- non-negative-integer?
  "A value is valid for since-seq / timeout-ms / max-events / wait-ms only if it is
   nil (use default) or a non-negative integer. Rejects strings, floats,
   negatives, and booleans (which are technically integers in cljs/JS)."
  [v]
  (or (nil? v)
      (and (number? v)
           (not (boolean? v))
           (integer? v)
           (not (neg? v)))))

(def ^:dynamic *request-aborted?*
  "Bound by mcp-handler for the synchronous part of a request; true once the
   client has gone away. Long-running handlers must capture it before going
   async."
  (constantly false))

(defn- claim-when-available
  "Promise of a claimed task, or nil once `deadline` passes or the client
   has gone away (a claim then would lock the card to a worker that never
   sees it). Retries the claim on every change to the board."
  [claim aborted? board-id deadline]
  (if-let [task (when-not (aborted?) (claim))]
    (js/Promise.resolve task)
    (let [remaining (- deadline (js/Date.now))]
      (if (and (pos? remaining) (not (aborted?)))
        (.then (boards/next-board-change board-id remaining)
               #(claim-when-available claim aborted? board-id deadline))
        (js/Promise.resolve nil)))))

(defmethod handle-tool "take_task" [_ {:keys [task-id repo-path worker-name worker-id note status move-to tags wait-ms]}]
  (when (and (nil? task-id) (nil? repo-path))
    (throw (js/Error. "Either task_id or repo_path is required")))
  (let [claim #(boards/take-task! {:task-id task-id :repo-path repo-path
                                   :worker-name worker-name :worker-id worker-id :note note
                                   :status status :move-to move-to :tags tags})
        respond (fn [task]
                  (if-not task
                    {:status "empty" :queue (or status "pending")}
                    (do (sse/broadcast-all! :task-updated {:task task :repo-path (:repo-path (boards/get-board (:board-id task)))})
                        {:task task})))]
    (cond
      (not (non-negative-integer? wait-ms))
      {:error "wait_ms must be a non-negative integer"}

      (or task-id (not (pos? wait-ms)))
      (respond (claim))

      :else
      (let [aborted? *request-aborted?*]
        (.then (claim-when-available claim
                                     aborted?
                                     (:id (boards/get-board-by-repo repo-path))
                                     (+ (js/Date.now) (min wait-ms max-wait-timeout-ms)))
               (fn [task]
                 (if-not (and task (aborted?))
                   (respond task)
                   ;; Back to the queue it came from, so the next worker can claim it.
                   (let [released (boards/update-task! (:id task) {:status (or status "pending") :release true
                                                                   :assignee (:assignee task)
                                                                   :note "claim released: requester disconnected"})]
                     (sse/broadcast-all! :task-updated {:task released :repo-path repo-path})
                     (respond nil)))))))))

(defmethod handle-tool "update_task" [_ {:keys [task-id] :as params}]
  (let [task (boards/update-task! task-id (select-keys (dissoc params :task-id) boards/update-task-allowed-keys))
        board (boards/get-board (:board-id task))
        unticked (boards/unticked-checklist-items task)]
    (sse/broadcast-all! :task-updated {:task task :repo-path (:repo-path board)})
    ;; Done-with-unticked-items is allowed (e.g. an item turned out not to
    ;; apply) but must be loud, so auditors don't mistake plans for results.
    (cond-> {:task task}
      (and (= "done" (:status task)) (seq unticked))
      (assoc :warning (str "Task is done with unticked checklist items: "
                           (str/join ", " unticked)
                           ". Tick them with results or remove them if they don't apply.")))))

(defn- ->field-keywords
  "Convert a vector of snake_case field name strings to kebab-case keywords.
   The MCP boundary always delivers strings; the keyword branch is defensive
   for non-MCP callers that pass keywords directly. Each element must be a
   string or keyword — anything else raises ex-info, which surfaces as an
   MCP tool error (isError: true) rather than a JSON-RPC server error."
  [fields]
  (when (seq fields)
    (mapv (fn [f]
            (cond
              (keyword? f) f
              (string? f) (util/snake->kebab f)
              :else
              (throw (ex-info (str "Invalid fields entry: " (pr-str f)
                                   " (expected string)")
                              {:invalid-field f}))))
          fields)))

(defmethod handle-tool "get_upstream" [_ {:keys [task-id depth fields]}]
  {:tasks (boards/get-upstream task-id {:depth depth :fields (->field-keywords fields)})})

(defmethod handle-tool "get_downstream" [_ {:keys [task-id depth fields]}]
  {:tasks (boards/get-downstream task-id {:depth depth :fields (->field-keywords fields)})})

(defmethod handle-tool "add_note" [_ {:keys [task-id author content]}]
  (let [note (boards/add-note! {:task-id task-id :author author :content content})
        task (boards/get-task task-id)
        board (boards/get-board (:board-id task))]
    (sse/broadcast-all! :task-updated {:task task :repo-path (:repo-path board)})
    {:note note}))

(defmethod handle-tool "release_task" [_ {:keys [task-id worker-name note author]}]
  (let [task (boards/release-task! task-id {:worker-name worker-name :note note :author author})
        board (boards/get-board (:board-id task))]
    (sse/broadcast-all! :task-updated {:task task :repo-path (:repo-path board)})
    {:task task}))

(defmethod handle-tool "add_board_column" [_ {:keys [repo-path status after]}]
  (let [board (boards/add-board-status! (:id (boards/ensure-board! repo-path)) status {:after after})]
    (sse/broadcast-all! :board-updated {:repo-path repo-path})
    board))

(defmethod handle-tool "remove_board_column" [_ {:keys [repo-path status move-to]}]
  (let [board (boards/get-board-by-repo repo-path)]
    (when-not board
      (throw (js/Error. (str "No board found for repo: " repo-path))))
    (let [updated (boards/remove-board-status! (:id board) status {:move-to move-to})]
      (sse/broadcast-all! :board-updated {:repo-path repo-path})
      updated)))

(defmethod handle-tool "board_active" [_ {:keys [repo-path since-min quiet-min status limit fields]}]
  (let [board (boards/get-board-by-repo repo-path)]
    (when-not board
      (throw (js/Error. (str "No board found for repo: " repo-path))))
    (boards/board-active (:id board) {:since-min since-min :quiet-min quiet-min
                                      :status status :limit limit :fields fields})))

(defmethod handle-tool "board_stats" [_ {:keys [repo-path hours bucket-minutes]}]
  (let [board (boards/get-board-by-repo repo-path)]
    (when-not board
      (throw (js/Error. (str "No board found for repo: " repo-path))))
    (boards/board-stats (:id board) {:hours hours :bucket-minutes bucket-minutes})))

;; Random name tool handler

(defmethod handle-tool "random_name" [_ {:keys [source category]}]
  (let [names (load-names)
        candidates (cond->> names
                     source
                     (filter (fn [n]
                               (str/includes? (str/lower-case (:source n))
                                              (str/lower-case source))))

                     category
                     (filter (fn [n]
                               (let [src (str/lower-case (:source n))
                                     patterns (get category-patterns (str/lower-case category))]
                                 (some #(str/includes? src %) patterns)))))
        candidates (if (seq candidates) candidates names)
        chosen (nth candidates (rand-int (count candidates)))]
    {:name (:name chosen)
     :source (:source chosen)
     :note (:note chosen)}))

(def ^:private valid-pr-states #{"open" "closed" "all"})

(defmethod handle-tool "list_github_prs" [_ params]
  (let [{:keys [project state limit]} params]
    (cond
      (nil? project)
      {:error "project is required (format: owner/repo)"}

      (and (some? state) (not (contains? valid-pr-states state)))
      {:error "Invalid state: must be 'open', 'closed', or 'all'"}

      (and (some? limit) (< limit 1))
      {:error "limit must be between 1 and 100"}

      :else
      (if-let [parsed (sessions/parse-project project)]
        (sessions/list-github-prs (assoc parsed :state state :limit limit))
        {:error (str "Invalid project format: " project)}))))

(def ^:private github-scope-prefix "github:")
(def ^:private session-scope-prefix "session:")

(defn- valid-scope?
  "A scope is valid if it's 'github:<owner>/<repo>' (strict GitHub slug,
   see `sessions/parse-project`) or 'session:<non-blank>'. Leading
   `github:` or `session:` prefixes inside the tail are rejected by
   `parse-project`'s regex, so `github:session:foo/bar` cannot sneak
   through the dispatcher."
  [scope]
  (cond
    (not (string? scope)) false

    (str/starts-with? scope github-scope-prefix)
    (let [project (subs scope (count github-scope-prefix))]
      (some? (sessions/parse-project project)))

    (str/starts-with? scope session-scope-prefix)
    (let [tail (subs scope (count session-scope-prefix))]
      (not (str/blank? tail)))

    :else false))

(defmethod handle-tool "wait_for_event" [_ params]
  (let [{:keys [scope since-seq timeout-ms max-events]} params]
    (cond
      (nil? scope)
      {:error "scope is required (format: 'github:owner/repo' or 'session:<id>')"}

      (not (valid-scope? scope))
      {:error (str "Invalid scope: " scope)}

      (not (non-negative-integer? since-seq))
      {:error "since_seq must be a non-negative integer"}

      (not (non-negative-integer? timeout-ms))
      {:error "timeout_ms must be a non-negative integer"}

      (not (non-negative-integer? max-events))
      {:error "max_events must be a non-negative integer"}

      :else
      (let [opts {:since-seq (or since-seq 0)
                  :timeout-ms (min (or timeout-ms max-wait-timeout-ms) max-wait-timeout-ms)
                  :max-events (or max-events 50)}]
        (if (str/starts-with? scope github-scope-prefix)
          ;; GitHub scopes go through github-events so the poller lifecycle
          ;; runs. Session scopes are passive — nothing to start, just
          ;; delegate straight to the event stream.
          (github-events/wait-for-scope! scope opts)
          (event-stream/wait-for-event (assoc opts :scope scope)))))))

;; Google Docs tool handlers

(defmethod handle-tool "gdocs_info" [_ {:keys [doc]}]
  (gdocs/info doc))

(defmethod handle-tool "gdocs_read" [_ {:keys [doc tab]}]
  (gdocs/read-doc doc tab))

(defn- resolve-write-markdown
  "Return the markdown content for gdocs_write: prefer inline `markdown`, else
   read `file` from disk. Throws if neither is usable."
  [markdown file]
  (cond
    (and markdown (not (str/blank? markdown))) markdown

    (and file (not (str/blank? file)))
    (try
      (fs/readFileSync file "utf8")
      (catch :default e
        (throw (ex-info (str "gdocs_write: cannot read file '" file "': "
                             (or (.-message e) (str e)))
                        {:code invalid-params :file file}))))

    :else
    (throw (ex-info "gdocs_write requires either `markdown` (inline content) or `file` (path)."
                    {:code invalid-params}))))

(defmethod handle-tool "gdocs_write" [_ {:keys [doc tab markdown file append dry-run]}]
  (let [content (resolve-write-markdown markdown file)]
    (gdocs/write-doc doc {:tab tab
                          :markdown content
                          :append? (boolean append)
                          :dry-run? (boolean dry-run)})))

(defmethod handle-tool :default [tool-name _]
  (throw (ex-info "Unknown tool" {:tool tool-name})))

;; MCP method handlers

(defmulti handle-method (fn [method _params] method))

(defmethod handle-method "initialize" [_ params]
  {:protocolVersion protocol-version
   :capabilities {:tools {}}
   :serverInfo server-info})

(defmethod handle-method "tools/list" [_ _]
  {:tools tools})

(defn- format-tool-result [result]
  (let [normalized (util/keys->snake result)]
    {:content [{:type "text"
                :text (js/JSON.stringify (clj->js normalized) nil 2)}]}))

(defn- format-tool-error [e]
  {:content [{:type "text"
              :text (str "Error: " (or (.-message e) (ex-message e) (str e)))}]
   :isError true})

(defmethod handle-method "tools/call" [_ params]
  (let [tool-name (:name params)
        ;; Normalize incoming args: snake_case -> kebab-case
        arguments (util/keys->kebab (or (:arguments params) {}))]
    (try
      ;; Validate required fields and types before dispatch.
      ;; `validate-tool-args` returns the (possibly coerced) args —
      ;; numeric-string fields like `{"line": "41"}` become real ints.
      (let [coerced (validate-tool-args tool-name arguments)
            result (handle-tool tool-name coerced)]
        ;; Normalize to Promise for consistent handling
        (-> (ensure-promise result)
            (.then format-tool-result)
            (.catch format-tool-error)))
      (catch :default e
        (format-tool-error e)))))

(defmethod handle-method :default [method _]
  (throw (ex-info "Method not found" {:method method :code method-not-found})))

;; HTTP handler

(defn- extract-bearer-token
  "Extract Bearer token from Authorization header."
  [^js req]
  (when-let [auth-header (.. req -headers -authorization)]
    (when (str/starts-with? auth-header "Bearer ")
      (subs auth-header 7))))

(defn- send-response! [^js res id result]
  (let [response (json-rpc-response id result)]
    (-> res
        (.status 200)
        (.json (clj->js response)))))

(defn- send-error! [^js res id code message]
  (let [response (json-rpc-error id code message)]
    (-> res
        (.status 200)
        (.json (clj->js response)))))

;; Methods that don't require authentication (MCP protocol handshake)
(def unauthenticated-methods
  #{"initialize" "tools/list"})

(defn- method-requires-auth?
  "Check if a method requires authentication.
   MCP protocol methods like 'initialize' and 'tools/list' must work
   without auth since clients call them before obtaining tokens."
  [method]
  (not (contains? unauthenticated-methods method)))

(defn mcp-handler
  "POST /mcp - MCP JSON-RPC endpoint
   Most methods require Bearer token authentication via API key or OAuth access token.
   Protocol methods (initialize, tools/list) are allowed without auth."
  [^js req ^js res]
  (let [body (.-body req)]
    (try
      (let [request (js->clj body :keywordize-keys true)
            id (:id request)
            method (:method request)
            params (:params request)
            token (extract-bearer-token req)]
        ;; Check auth for methods that require it
        (if (and (method-requires-auth? method)
                 (not (oauth/verify-token token)))
          ;; No valid token for authenticated method - return 401
          (-> res
              (.status 401)
              (.json #js {:error "Unauthorized"
                          :message "Valid Bearer token required"}))
          ;; Auth OK or not required - process request
          (try
            (let [closed? (atom false)
                  _ (.on res "close" #(reset! closed? true))
                  result (binding [*request-aborted?* #(deref closed?)]
                           (handle-method method params))]
              ;; Handle Promise results (for future async tools)
              (if (instance? js/Promise result)
                (-> result
                    (.then (fn [r] (send-response! res id r)))
                    (.catch (fn [e]
                              (let [data (ex-data e)
                                    code (or (:code data) internal-error)]
                                (send-error! res id code (.-message e))))))
                ;; Synchronous result
                (send-response! res id result)))
            (catch :default e
              (let [data (ex-data e)
                    code (or (:code data) internal-error)]
                (send-error! res id code (.-message e)))))))
      (catch :default _
        (send-error! res nil parse-error "Parse error")))))

(defn setup-routes [^js app]
  (.post app "/mcp" mcp-handler))
