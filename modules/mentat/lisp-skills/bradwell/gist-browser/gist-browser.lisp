;;;; gist-browser.lisp --- Gist web app UI testing with agent-browser

(defpackage #:gist-browser
  (:use #:cl)
  (:documentation "Log in to and test the Gist web app with agent-browser.

This is Bob's private workflow, not Bradwell team policy; teammates don't
use it. Keep its accounts, profiles and secrets out of the repo, shared
tooling, team docs and shared AWS stores, and don't make repo tooling
depend on them.

Drive the browser with AGENT-BROWSER:RUN; read (doc 'agent-browser) first.
Calls from a worktree share its browser, so keep one session. Use the
chrome skill only for Bob's own Chrome profile.
Never use AGENT-BROWSER:REACH: it sends pages to Jev, which Bob keeps out
of work.

A request to test Gist locally or on dev approves logging in with the
matching saved profile; read (doc 'gist-browser \"accounts\") first.
Production login and test-data changes need Bob's explicit request and
confirmation; leave customer data untouched. Confirm the authenticated app
loaded before interaction checks or screenshots.

To test a branch end to end, use its dev-mode environment on dev EKS (the
local-dev skill's task preview:dev) and log in with the dev profile and
--url <env-url>/login; see (doc 'gist-browser \"branch-environments\").
Report the environment, whether content came from the model or was
mocked, and only what you saw: a mocked check does not prove real output.
Network listings include Authorization headers, so return only the fields
you need. To render exact assistant
text without the model, or serve a worktree's client against the dev API,
read (doc 'gist-browser \"rendering-tests\")."))
