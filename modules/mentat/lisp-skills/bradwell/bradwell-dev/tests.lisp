;;;; tests.lisp --- Offline tests for the bradwell-dev skill

(defpackage #:bradwell-dev-tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:bradwell-dev-tests)

(defparameter *workflow* "jobs:
  Python-Unit-Tests:
    steps:
      - name: Install dependencies
        env:
          IGNORED: install-only
        run: uv sync --all-extras

      - name: Run pytest
        if: steps.check.outputs.has_tests == 'true'
        working-directory: ${{ matrix.workspace }}
        env:
          OPENAI_API_KEY: test-openai-api-key
          # Dependabot cannot read secrets.
          ANTHROPIC_API_KEY: ${{ secrets.ANTHROPIC_API_KEY || 'test-anthropic-api-key' }}

          JSON: '{\"type\":\"service_account\",\"note\":\"it''s\"}'
          USE_LOCAL_PROMPTS: \"true\"
        run: uv run --no-sync pytest
      - name: Later
        env:
          LATER: no
")

(defun expect-error (message thunk)
  (let ((condition (nth-value 1 (ignore-errors (funcall thunk)))))
    (assert (and condition (search message (princ-to-string condition)))
            () "Expected an error mentioning ~S, got ~A." message condition)))

(defun run-tests ()
  (assert (equal (bradwell-dev::pytest-environment *workflow*)
                 '(("OPENAI_API_KEY" . "test-openai-api-key")
                   ("ANTHROPIC_API_KEY" . "test-anthropic-api-key")
                   ("JSON" . "{\"type\":\"service_account\",\"note\":\"it's\"}")
                   ("USE_LOCAL_PROMPTS" . "true"))))
  (expect-error "no Run pytest"
                (lambda () (bradwell-dev::pytest-environment "jobs:\n  steps:\n")))
  (expect-error "No local value"
                (lambda () (bradwell-dev::pytest-environment
                            "      - name: Run pytest
        env:
          KEY: ${{ secrets.KEY }}
")))
  ;; Every tmux message for a missing server or session means nothing runs.
  (dolist (err '("no server running on /private/tmp/tmux-501/default"
                 "error connecting to /private/tmp/tmux-501/default (No such file or directory)"
                 "can't find window: bradwell-dev"
                 "can't find session: bradwell-dev"))
    (assert (bradwell-dev::no-session-p err) () "Not treated as no session: ~S" err))
  (assert (not (bradwell-dev::no-session-p "unknown option -- z")))
  ;; Python steps use the worktree's own .venv and replace a link to another.
  (let* ((root (uiop:ensure-directory-pathname
                (format nil "~Abradwell-dev-test-~D/" (uiop:temporary-directory) (random 1000000))))
         (shared (merge-pathnames "shared-venv/" root))
         (worktree (merge-pathnames "worktree/" root))
         (venv (uiop:native-namestring (merge-pathnames ".venv" worktree))))
    (unwind-protect
         (progn
           (ensure-directories-exist (merge-pathnames "services/demo-py/" worktree))
           (ensure-directories-exist (merge-pathnames ".github/workflows/" worktree))
           (ensure-directories-exist shared)
           (with-open-file (s (merge-pathnames "services/demo-py/pyproject.toml" worktree)
                              :direction :output))
           (with-open-file (s (merge-pathnames ".github/workflows/ci-checks.yml" worktree)
                              :direction :output)
             (write-string *workflow* s))
           (sb-posix:symlink (string-right-trim "/" (uiop:native-namestring shared)) venv)
           (let ((steps (bradwell-dev::test-steps worktree "services/demo-py" nil)))
             (assert (null (probe-file venv)))
             (assert (uiop:directory-exists-p shared))
             (dolist (step steps)
               (assert (equal (assoc "UV_PROJECT_ENVIRONMENT" (third step) :test #'string=)
                              (cons "UV_PROJECT_ENVIRONMENT" venv))))))
      (uiop:delete-directory-tree root :validate t)))
  ;; TypeScript steps build every workspace package the client and services import.
  (let ((root (uiop:ensure-directory-pathname
               (format nil "~Abradwell-dev-ts-~D/" (uiop:temporary-directory) (random 1000000)))))
    (unwind-protect
         (progn
           (ensure-directories-exist (merge-pathnames "client/" root))
           (ensure-directories-exist (merge-pathnames "node_modules/" root))
           (with-open-file (s (merge-pathnames "client/package.json" root) :direction :output)
             (write-string "{}" s))
           (let ((commands (mapcar #'first (bradwell-dev::test-steps root "client" '("a.test.ts")))))
             (dolist (package '("packages/public-errors" "packages/docx-proposals"
                                "services/services-common"))
               (assert (member (format nil "--workspace=~A" package) commands
                               :key #'fourth :test #'equal)
                       () "No build step for ~A." package))
             (assert (equal (car (last commands))
                            '("npm" "test" "--workspace=client" "--" "a.test.ts")))))
      (uiop:delete-directory-tree root :validate t)))
  ;; The real workflow still parses, so the skill tracks CI's env.
  (let ((workflow (merge-pathnames "source/gist/bradwell-monorepo/.github/workflows/ci-checks.yml"
                                   (user-homedir-pathname))))
    (when (uiop:file-exists-p workflow)
      (let ((environment (bradwell-dev::pytest-environment (uiop:read-file-string workflow))))
        (assert (assoc "OPENAI_API_KEY" environment :test #'string=))
        (assert (notany (lambda (entry) (search "${{" (cdr entry))) environment)))))
  (format t "bradwell-dev tests passed~%")
  t)
