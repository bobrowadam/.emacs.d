# Testing a branch in its dev-mode environment

## Start the environment

- The worktree's branch must contain `task preview:dev`. If the branch is
  older than that, merge `origin/main` into it (no force-push needed) and
  push first.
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
- Leave the environment up when you finish. `task preview:down` deletes it
  and its database, so ask before running it.

## Log in

```lisp
(agent-browser:run "auth" "login" "gist-dev-agent-browser"
                   "--url" "https://dev-<owner>-<branch>--<hash>.dev.gist.legal/login")
```

The environment uses the shared dev Cognito pool, so the dev profiles work.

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
the pods rather than assuming it from the request:

```sh
kubectl logs -n <namespace> deploy/research-service --since=10m | grep '"response_mode"'
kubectl logs -n <namespace> deploy/chats-service --since=10m | grep -A12 '<log message>'
```

chats logs in multi-line pretty format: the fields follow the message line
on indented lines. Filter out headers and tokens before printing.
