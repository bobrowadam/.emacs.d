;;;; task.lisp --- Bradwell task lifecycle for the Mentat Lisp kernel

(defpackage #:task
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command)
  (:import-from #:mentat-http #:obj #:jget)
  (:export #:create-issue #:start #:start-child #:*repository*)
  (:documentation
   "Confirm a Linear issue per implementation scope, including additions.
Before fixes search LINEAR:SEARCH-ISSUES by component and
SESSIONS:SEARCH-SESSIONS by symbol. Read matching reports and worktree
diffs. Reuse existing work and flag conflicts.

Before drafting or filing read (doc 'task \"issues\"). Show concise drafts;
get approval for each revision. File only approved text via TASK, never
ad hoc GraphQL. Filing doesn't authorize starting; starting doesn't authorize
edits, comments, commits, pushes, PRs or status changes.

Include issue IDs and URLs in handoffs. Authorized read-only incident checks
can precede filing. Specify checks and defer edits until issue and handoff
are approved. Reuse suitable sessions or use WORKTREE:CREATE (:SETUP NIL
if appropriate) and SESSIONS:CREATE. Never borrow closed issues.

Report setup logs. Before retry inspect issue, branch, checkout and session;
never overwrite or silently reuse work. Ask before In Progress; use
LINEAR:SET-STATE with expected state and in_progress_state ID.

Before push or PR read (doc 'task \"publish\"); merge: (doc 'merge-deploy);
closing or handing off superseded work: (doc 'task \"close\");
cleanup: (doc 'worktree \"cleanup\")."))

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

(defparameter *priorities* '((:urgent . 1) (:high . 2) (:medium . 3) (:low . 4))
  "Linear priority numbers for CREATE-ISSUE's PRIORITY keywords.")

(defun create-issue (title description &key project labels parent priority cycle)
  "Create an approved BRA issue assigned to Bob and return its details.
PROJECT is an optional project name; LABELS an optional list of exact label
names; PARENT an optional parent issue identifier, making it a sub-issue.
PRIORITY is :URGENT, :HIGH, :MEDIUM or :LOW.  CYCLE :CURRENT adds the issue
to the team's active cycle; refuse when the team has none.
Refuse a title Bob already used for a BRA issue in the last day.
A cancelled or timed-out call may still have created the issue: look for it
in LINEAR:ASSIGNED-ISSUES before retrying, because search indexes new issues
late."
  (check-issue-fields title description project labels)
  (when parent (require-text parent "Parent issue"))
  (when (and priority (not (assoc priority *priorities*)))
    (error "Priority must be one of ~{~S~^, ~}, not ~S." (mapcar #'car *priorities*) priority))
  (unless (member cycle '(nil :current))
    (error "Cycle must be :CURRENT or NIL, not ~S." cycle))
  (let ((duplicates (recent-duplicates title)))
    (when (plusp (length duplicates))
      (error "You created ~A with this title in the last day (~A); refusing to create a duplicate."
             (jget duplicates 0 "identifier") (jget duplicates 0 "url"))))
  (let* ((data (linear:graphql
                "query ($team: String!, $project: String!, $labels: [String!]!, $parent: String!,
                        $byProject: Boolean!, $byLabel: Boolean!, $byParent: Boolean!) {
                   viewer { id }
                   issue(id: $parent) @include(if: $byParent) { id }
                   teams(first: 2, filter: { key: { eq: $team } }) { nodes { id activeCycle { id } } }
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
         (team (one (jget data "teams" "nodes") "team" *team-key*))
         (team-id (jget team "id"))
         (input (obj "title" title "description" description "teamId" team-id
                     "assigneeId" (jget data "viewer" "id"))))
    (when project
      (setf (gethash "projectId" input) (project-id project team-id (jget data "projects" "nodes"))))
    (when labels
      (setf (gethash "labelIds" input) (label-ids labels team-id (jget data "issueLabels" "nodes"))))
    (when parent
      (setf (gethash "parentId" input) (jget data "issue" "id")))
    (when priority
      (setf (gethash "priority" input) (cdr (assoc priority *priorities*))))
    (when cycle
      (let ((active (jget team "activeCycle")))
        (unless (hash-table-p active)
          (error "Team ~A has no active cycle." *team-key*))
        (setf (gethash "cycleId" input) (jget active "id"))))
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
  "Start a confirmed ISSUE or create one from approved TITLE and DESCRIPTION.
Fetch origin/main, create the issue worktree, link shared files and start
setup jobs. Open an undisplayed independent session in the calling profile;
ROLE is explicit, not inherited. Refuse missing profiles and invalid roles.
The handoff waits for instructions. Return issue, branch, directory, setup
jobs, session (session_id) and in_progress_state. Check the job logs and
SESSIONS:LIST-SESSIONS for that directory."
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
