;;;; task.lisp --- Bradwell task lifecycle for the Mentat Lisp kernel

(defpackage #:task
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command)
  (:import-from #:mentat-http #:obj #:jget)
  (:export #:create-issue #:start #:start-child #:*repository*)
  (:documentation
   "Start Bradwell tasks from Linear issues in new worktrees and sessions.

Every implementation task needs a confirmed Linear issue before work starts,
including added scope in an existing session. Include each applicable issue
ID and URL in the handoff. Reuse existing issues; search with
LINEAR:SEARCH-ISSUES before assuming none exists. Do not route ordinary tasks
through issue decomposition. Create issues only with these functions, never
with ad hoc GraphQL.

Before proposing fixes, check for open issues and live sessions already
changing the same code: LINEAR:SEARCH-ISSUES on the component and
SESSIONS:SEARCH-SESSIONS on its key symbols, then read that session's
latest report and worktree diff.  Hand overlapping fixes to that work and
flag any fix that pulls the other way, rather than proposing it twice.

Drafting a new issue: write a short title and description. Do not add
acceptance criteria, requirements, plans or scope Bob did not state. Ask a
focused question if an unknown fact affects the meaning. Show the draft and
ask whether Bob approves or wants to add details; create only the approved
draft, and get approval again for a revised one. A project is optional.
Draft approval does not authorize implementation, status changes or other
follow-up actions.

If Bob authorized an incident handoff that starts with read-only
verification, the issue gate need not delay that verification. While the
issue draft awaits approval, use an existing suitable session and checkout
or start a separate one with SESSIONS:CREATE and WORKTREE:CREATE (use
:SETUP NIL if no dependencies are needed). State in the handoff what to
verify and that code changes must wait for a confirmed issue and an
authorized implementation handoff; don't borrow a closed issue for a
related symptom just to pass the gate.

  (task:create-issue title description)     in the current worktree
  (task:start :issue \"BRA-123\")             new worktree and session
  (task:start :title title :description text :labels (list \"Bug\"))
  (task:start-child (mentat-kernel:session-id) :issue \"BRA-123\")
                                            the same, as this session's sub-session

CREATE-ISSUE makes a BRA issue assigned to Bob and changes nothing else.
After a failed or canceled request, look for the approved issue before
retrying. CREATE-ISSUE also refuses an exact title Bob used in the last day.
Find label names with LINEAR:LIST-LABELS. Pass :PARENT \"BRA-123\" to create a
sub-issue of that issue. LINEAR:ISSUE omits parent and children, so verify
the link with a read-only LINEAR:GRAPHQL query for parent { identifier }.

START fetches or creates the issue, fetches origin/main, creates a worktree
on a branch named from the issue, links shared files, starts dependency setup
in the background and starts an undisplayed Mentat session in the calling
session's profile. Pass :ROLE to select a role; it is not inherited.
START-CHILD does the same in a sub-session of PARENT-ID; see
SESSIONS:CREATE and WORKTREE:CLEAN-CHILDREN.
Its handoff tells it to wait for instructions; the
result's session has its session_id.
Use SESSIONS:LIST-SESSIONS on the directory to check session status.
Report the setup log paths from the result; read those logs to check
whether setup finished. After a failed or canceled start, inspect the issue,
branch, worktree and session before retrying. Never delete, reset, overwrite,
or silently reuse an existing branch or worktree. Starting does not authorize
comments, commits, pushes, PRs or status changes. Ask Bob before moving the
issue to In Progress. Use LINEAR:SET-STATE with the expected current state
and the result's in_progress_state ID as the target.

Before the first push, offer to squash unpushed commits that one later
commit reverses, such as a migration or table that was dropped, so the PR
never adds and removes it.  Call it \"rebase and squash\", not \"fold in\",
which Bob reads as unclear.  Rewrite only with his approval:
- Commit uncommitted work as a temporary WIP commit, never a stash, and
  point a backup branch at it.
- Run git rebase -i with GIT_SEQUENCE_EDITOR='cp TODO-FILE', reordering
  picks so the reversed commits are fixups of the commit that keeps the
  final design.
- A modify/delete conflict on a file the final tree deletes resolves with
  git rm.
- Confirm git diff --quiet WIP HEAD, so the final tree is unchanged.
- Amend each surviving message to describe the final design, since fixups
  keep the first commit's message.
- Report the backup branch and delete it only after Bob accepts.

PRs: when PR creation is authorized, include the issue IDs and URLs in its
description, written in the format (doc 'github) gives for PR descriptions;
read it before gh pr create, since the repository's PR habits differ.  The
Require Linear Issue check also needs a PR comment with a Linear issue URL;
IDs in the title, description or branch do not pass. Check the live workflow
before publishing. Get authorization for any comment not already covered. Do
not use /linear to create a duplicate issue. When no issue exists, /linear
creates one only if the PR title and description name no BRA ID; otherwise
it links that issue, even a Done one, so refer to related PRs by number
until it has run. Verify the links and a passing Require Linear Issue check
before reporting a PR ready. If it fails, inspect and report why, even if
the code checks passed.

Read (doc 'merge-deploy) for merging. Clean up with WORKTREE:FINISH. For
cleanup from your own live worktree session, have Bob run
M-x bob/mentat-kill-session-and-worktree from that session. With C-u, it
lists dirty files for explicit discard confirmation."))

(in-package #:task)

(defparameter *repository* (uiop:native-namestring "~/source/gist/bradwell-monorepo/")
  "Main Bradwell checkout.")

(defparameter *team-key* "BRA")

(defparameter *shared-files* '("pyrightconfig.json" ".mentat/checks")
  "Files in the main checkout that each worktree links to.
Not .venv: uv syncs install the worktree's own workspace packages into it.")

(defparameter *setup-script*
  "set -e
# The docx-editor tarballs are gitignored; reuse the main checkout's and
# download them only when a manifest needs a version it lacks.
mkdir -p vendor/docx-editor
cp -n \"$0\"/vendor/docx-editor/*.tgz vendor/docx-editor/ 2>/dev/null || true
for tarball in $(git grep -hoE 'vendor/docx-editor/[^\"]+[.]tgz' -- '*package.json' | sort -u); do
  [ -f \"$tarball\" ] || missing=1
done
[ -z \"$missing\" ] || npm run setup:docx-editor-tarballs
npm install && npm run build:services-common"
  "Shell script that installs a new worktree's dependencies; $0 is the main checkout.")

;;; Issues

(defun require-text (value name)
  (unless (str:non-blank-string-p value)
    (error "~A must be a nonblank string, not ~S." name value)))

(defun one (nodes what name)
  (unless (= 1 (length nodes))
    (error "Expected one ~A named ~A, found ~D." what name (length nodes)))
  (aref nodes 0))

(defun recent-duplicates (title)
  "Return BRA issues Bob created in the last day with exactly TITLE."
  (linear:connection-nodes
   (linear:query-field
    "query ($title: String!, $team: String!) {
       issues(first: 5, filter: { title: { eq: $title }, team: { key: { eq: $team } },
                                  creator: { isMe: { eq: true } }, createdAt: { gt: \"-P1D\" } }) {
         nodes { identifier url }
       }
     }"
    (obj "title" title "team" *team-key*) "issues")))

(defun label-ids (names team-id nodes)
  "Resolve each label in NAMES to the one team or workspace label named so."
  (map 'vector
       (lambda (name)
         (jget (one (remove-if-not (lambda (label)
                                     (and (equal name (jget label "name"))
                                          (let ((team (jget label "team")))
                                            (or (not (hash-table-p team))
                                                (equal team-id (jget team "id"))))))
                                   nodes)
                    "label" name)
               "id"))
       names))

(defun project-id (name team-id nodes)
  "Resolve NAME to the one project of TEAM-ID with that name."
  (jget (one (remove-if-not (lambda (project)
                              (find team-id (jget project "teams" "nodes")
                                    :key (lambda (team) (jget team "id")) :test #'equal))
                            nodes)
             "project" name)
        "id"))

(defun check-issue-fields (title description project labels)
  (require-text title "Issue title")
  (require-text description "Issue description")
  (when project (require-text project "Project name"))
  (unless (listp labels) (error "Labels must be a list of names, not ~S." labels))
  (dolist (label labels) (require-text label "Label name")))

(defun create-issue (title description &key project labels parent)
  "Create an approved BRA issue assigned to Bob and return its details.
PROJECT is an optional project name; LABELS an optional list of exact label
names; PARENT an optional parent issue identifier, making it a sub-issue.
Refuse a title Bob already used for a BRA issue in the last day."
  (check-issue-fields title description project labels)
  (when parent (require-text parent "Parent issue"))
  (let ((duplicates (recent-duplicates title)))
    (when (plusp (length duplicates))
      (error "You created ~A with this title in the last day (~A); refusing to create a duplicate."
             (jget duplicates 0 "identifier") (jget duplicates 0 "url"))))
  (let* ((data (linear:graphql
                "query ($team: String!, $project: String!, $labels: [String!]!, $parent: String!,
                        $byProject: Boolean!, $byLabel: Boolean!, $byParent: Boolean!) {
                   viewer { id }
                   issue(id: $parent) @include(if: $byParent) { id }
                   teams(first: 2, filter: { key: { eq: $team } }) { nodes { id } }
                   projects(first: 20, filter: { name: { eq: $project } }) @include(if: $byProject) {
                     nodes { id teams { nodes { id } } }
                   }
                   issueLabels(first: 100, filter: { name: { in: $labels } }) @include(if: $byLabel) {
                     nodes { id name team { id } }
                   }
                 }"
                (obj "team" *team-key* "project" (or project "") "labels" (coerce labels 'vector)
                     "parent" (or parent "") "byProject" (and project t) "byLabel" (and labels t)
                     "byParent" (and parent t))))
         (team-id (jget (one (jget data "teams" "nodes") "team" *team-key*) "id"))
         (input (obj "title" title "description" description "teamId" team-id
                     "assigneeId" (jget data "viewer" "id"))))
    (when project
      (setf (gethash "projectId" input) (project-id project team-id (jget data "projects" "nodes"))))
    (when labels
      (setf (gethash "labelIds" input) (label-ids labels team-id (jget data "issueLabels" "nodes"))))
    (when parent
      (setf (gethash "parentId" input) (jget data "issue" "id")))
    (let ((identifier (jget (linear:mutate "mutation ($input: IssueCreateInput!) {
                                              issueCreate(input: $input) { success issue { identifier } }
                                            }"
                                           (obj "input" input) "issueCreate")
                            "issue" "identifier")))
      (handler-case (linear:issue identifier)
        (error (condition)
          (error "Created ~A, but reading it failed: ~A Do not create it again." identifier condition))))))

;;; Starting a task

(defparameter *ignored-words* '("a" "an" "and" "for" "in" "of" "on" "the" "to" "with"))

(defun slug (title)
  "Return a compact branch slug of up to three significant words of TITLE."
  (let* ((words (remove-if (lambda (word) (member word *ignored-words* :test #'string=))
                           (str:words (substitute-if #\Space (lambda (char) (not (alphanumericp char)))
                                                  (string-downcase title)))))
         (slug (str:join "-" (subseq words 0 (min 3 (length words))))))
    (if (string= slug "") "task" (subseq slug 0 (min 24 (length slug))))))

(defun branch-name (issue)
  (format nil "~A-~A" (jget issue "identifier") (slug (jget issue "title"))))

(defun in-progress-state (issue)
  "Return ISSUE's team state named In Progress, or its only started state."
  (let ((states (coerce (jget issue "team" "states" "nodes") 'list)))
    (or (find "In Progress" states :key (lambda (state) (jget state "name")) :test #'string-equal)
        (let ((started (remove "started" states :key (lambda (state) (jget state "type"))
                                                :test-not #'equal)))
          (and (= 1 (length started)) (first started))))))

(defun link-shared-files (directory)
  "Link DIRECTORY's shared files to the main checkout's, leaving existing paths."
  (dolist (name *shared-files*)
    (let ((target (concatenate 'string *repository* name))
          (link (concatenate 'string directory name)))
      (when (and (probe-file target) (not (worktree::path-exists-p link)))
        (ensure-directories-exist link)
        (sb-posix:symlink (string-right-trim "/" target) link)))))

(defun bradwell-setup (directory)
  "Link shared files and install dependencies in the background."
  (link-shared-files directory)
  (worktree:start-job "bradwell-worktree-setup"
                      (list "sh" "-c" *setup-script* *repository*)
                      directory))

(defun python-setup (directory)
  "Sync DIRECTORY's own uv environment in the background, so Pyright finds .venv."
  (worktree:start-job "bradwell-python-setup" '("uv" "sync" "--all-extras") directory))

(defun handoff (issue worktree)
  (format nil "Linear task ~A: ~A~%~%~A~%~%Issue: ~A~%Branch: ~A~%Worktree: ~A~%~%~
Dependency setup is running in the background; logs: ~{~A~^, ~}~%~
Read the repository instructions and this task context, but do not start ~
implementation. Wait for further user instructions.~%~%~
Preserve this issue ID and URL when continuing work or adding scope; confirm ~
issues for any additional implementation scope. When PR creation is authorized, ~
include the applicable issue IDs and URLs in its description. Require Linear ~
Issue also needs a PR comment containing a Linear issue URL; title, body and ~
branch IDs alone do not pass. Obtain authorization for any comment not already ~
covered. Do not create duplicate issues. Verify the intended issue links and a ~
passing Require Linear Issue check before reporting PR readiness."
          (jget issue "identifier") (jget issue "title")
          (let ((text (jget issue "description"))) (if (stringp text) text "No description supplied."))
          (jget issue "url") (jget worktree "branch") (jget worktree "directory")
          (or (map 'list (lambda (job) (jget job "log")) (jget worktree "setup")) '("none"))))

(defun start (&key issue title description project labels role)
  "Start a confirmed task: the existing ISSUE identifier, or a new issue from
the approved TITLE, DESCRIPTION, optional PROJECT and LABELS.  Create its
worktree and an independent, undisplayed Mentat session in the calling
session's profile.  ROLE optionally selects a prompt.  Refuse to start
without a configured profile or with an invalid role.  Return the issue,
branch, directory, setup jobs, session and in_progress_state."
  (start-task nil issue title description project labels role))

(defun start-child (parent-id &key issue title description project labels role)
  "Start a confirmed task as START does, in a sub-session of PARENT-ID."
  (check-type parent-id string)
  (start-task parent-id issue title description project labels role))

(defun start-task (parent issue title description project labels role)
  (if issue
      (require-text issue "Issue identifier")
      (check-issue-fields title description project labels))
  (unless (uiop:directory-exists-p *repository*)
    (error "Bradwell checkout does not exist: ~A" *repository*))
  (let* ((profile (or (sessions:current-profile)
                      (error "Cannot start a task without a configured Mentat profile. Run task:start from a session in the intended profile.")))
         (role (sessions:check-role role))
         (created (null issue))
         (issue (if issue (linear:issue issue) (create-issue title description :project project :labels labels)))
         (worktree nil))
    (handler-case
        (progn
          (worktree::git *repository* '("fetch" "origin" "main"))
          (setf worktree (worktree:create *repository* (branch-name issue)
                                          :setup (append worktree:*setup-functions* (list #'bradwell-setup #'python-setup))))
          (obj "issue" issue
               "branch" (jget worktree "branch")
               "directory" (jget worktree "directory")
               "setup" (jget worktree "setup")
               "session" (sessions:create (jget worktree "directory")
                                         :parent parent
                                         :profile profile
                                         :role role
                                         :name (format nil "~A ~A" (jget issue "identifier") (jget issue "title"))
                                         :prompt (handoff issue worktree))
               "in_progress_state" (or (in-progress-state issue) 'null)))
      (error (condition)
        (cond (worktree
               (error "Worktree created at ~A, but task startup failed: ~A Do not recreate it."
                      (jget worktree "directory") condition))
              (created
               (error "Linear issue ~A was created, but task startup failed: ~A Inspect it before retrying."
                      (jget issue "identifier") condition))
              (t (error condition)))))))
