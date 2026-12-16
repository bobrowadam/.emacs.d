# Testing a branch in its dev-mode environment

## Start the environment

- The worktree's branch must contain `task preview:dev`. If the branch is
  older than that, merge `origin/main` into it locally. Skaffold builds from
  the worktree, so don't push the merge unless asked: it would change the PR.
- Check the role with
  `aws sts get-caller-identity --profile bradwell-dev`; it must be
  `AdministratorAccess`.
- Start it as a job, since Skaffold keeps running:

  ```lisp
  (start-job "task preview:dev"
             (lambda () (run-command '("task" "preview:dev") :stream t))
             :notify '("Deployments stabilized"))
  ```

  The first build takes about 5–8 minutes. "Deployments stabilized" can fire
  early, before the app pods exist, so poll
  `kubectl get pods -n <namespace> --no-headers` inside one Lisp call until
  every service pod is `1/1 Running`.
- `task preview:info` gives the namespace and the URL.
- The ingress serves 503 for a minute or two after the pods are running, and
  `auth login` then fails with "Timed out waiting for username field". Check
  the page snapshot for the 503, wait about a minute and log in again.
- Leave the environment up when you finish. `task preview:down` deletes it
  and its database, so ask before running it.

## Log in

```lisp
(agent-browser:run "auth" "login" "gist-dev-agent-browser"
                   "--url" "https://dev-<owner>-<branch>--<hash>.dev.gist.legal/login")
```

The environment uses the shared dev Cognito pool, so the dev profiles work.

## Check file citations

The environment has its own empty database, so upload a file first:

1. Write a short `.txt` contract with numbered clauses to a temp directory.
2. `(agent-browser:run "upload" "input[type=file]" PATH)`, fill the composer,
   then `press Enter`: the send button can stay disabled after a `fill`.
3. Wait about a minute for the answer, then screenshot it.

The client replaces `<cite>` with numbered chip buttons, so a DOM query for
`cite` finds nothing even when citations work; judge from the screenshot.
`find text N click` can match a hidden copy of the number, so click a chip
with `mouse move X Y`, `mouse down`, `mouse up` at its screenshot position.
A working chip opens the file beside the chat with the passage highlighted.

## Check what the client sends

`network requests` returns full headers, including bearer tokens. Never print
the raw result; map it to the fields you need:

```lisp
(map 'list (lambda (q) (list (gethash "postData" q) (gethash "status" q)))
     (gethash "requests"
              (agent-browser:run "network" "requests" "--method" "POST"
                                 "--filter" "webapp-agent")))
```

Clear the log with `network requests --clear` before each action so you only
see that action's requests.

## Simulate an older or failing backend

Block an endpoint and reload so the client takes its fallback path, which is
also how an old client or a rollback looks to the server:

```lisp
(agent-browser:run "network" "route" "**/api/chats/models*" "--abort")
;; reload, act, check
(agent-browser:run "network" "unroute")
```

## Read service logs

Verify server-side behavior (served model, the mode used, warn logs) from
the pods rather than assuming it from the request. The namespace is on dev
EKS, so pass `--context` with the name from
`kubectl config get-contexts -o name | grep bradwell-dev-eks`; the default
context may be minikube.

```sh
kubectl logs -n <namespace> deploy/research-service --since=10m | grep '"response_mode"'
kubectl logs -n <namespace> deploy/chats-service --since=10m | grep -A12 '<log message>'
```

chats logs in multi-line pretty format: the fields follow the message line
on indented lines. Filter out headers and tokens before printing.

When a chat shows its typing dots after the answer text, check whether the
turn is slow or stuck before blaming the environment: filter research-service
JSON logs by the user's `user_id` and read `llm_call_timing` and
`webapp_agent_model_stream_timing` durations, then find chats-service
`request completed` for `/webapp-agent/<chat-id>/send`. A long final model
call keeps the dots up after a short visible answer.
