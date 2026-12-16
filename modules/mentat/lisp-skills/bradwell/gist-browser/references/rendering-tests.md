# Testing how the UI renders given content

Use this when a check needs the chat UI to render exact text (security
payloads, Markdown edge cases), or needs a worktree's client against real
dev data.

## Render exact assistant text without the model

The live agent may refuse or rewrite the text you need, so mock the
chat's messages response instead of prompting for it.

1. In an existing chat, read the real messages body in the page and edit
   it there, so the shape matches what the client expects:

   ```lisp
   (agent-browser:run "eval" "--stdin" :input
     "(async () => { const k = Object.keys(localStorage).find(k => k.endsWith('.idToken'));
       const r = await fetch('/api/chats/CHAT_ID/messages?limit=50',
         {headers: {Authorization: 'Bearer ' + localStorage.getItem(k)}});
       const j = await r.json();
       j.data[1].parts[0].text = `PAYLOAD`;   // assistant message
       j.links = {current: j.links.current};  // drop cursors so it doesn't page
       return JSON.stringify(j); })()")
   ```

   Write PAYLOAD as a JS template literal so quotes and newlines need no
   escaping. Keep only `links.current`: the client follows the previous and
   next cursors, and the route returns the same body every time.
2. Route the endpoint with the result and reload:
   `(agent-browser:run "network" "route" "**/api/chats/CHAT_ID/messages*" "--body" body)`.
3. Inspect the DOM with `eval` (for example the `.markdown-body` contents,
   `document.title`, image `naturalWidth`) and take a screenshot.
4. Run `network unroute` when done.

When reporting, say the answer was mocked. A mock proves only how the
client renders that text, not features that depend on real model output
or stored data, such as citation chips opening a file. Check those with a
real chat in the branch's dev-mode environment
(references/branch-environments.md) before claiming them.

## Serve a worktree's client against the dev API

Run Vite in production mode from `client/` on a free port, with the
`.env.development` Cognito values and the dev origin as the API endpoint:

```lisp
(start-job "vite"
  (lambda ()
    (run-command '("npx" "vite" "--mode" "production" "--port" "3017")
                 :stream t
                 :environment '(("VITE_COGNITO_USER_POOL_ID" . "...")  ; from .env.development
                                ("VITE_COGNITO_CLIENT_ID" . "...")
                                ("VITE_COGNITO_DOMAIN" . "auth.dev.gist.legal")
                                ("VITE_AWS_REGION" . "us-east-1")
                                ("VITE_API_ENDPOINT" . "https://dev.gist.legal")
                                ("VITE_ENVIRONMENT" . "dev"))))
  :directory ".../client/")
```

- Set `VITE_API_ENDPOINT` to the origin without `/api`. The proxy keeps the
  request path, so `/api` in the target doubles it and every call returns
  404. The `alb.dev` endpoint in `.env.development` doesn't resolve from
  the Mac.
- Pick a port away from 3000 and 3001. When local minikube runs,
  kubectl port-forwards hold those, and the browser can reach the forward
  instead of Vite.
- Start the browser with `--ignore-https-errors` for the self-signed
  certificate. It's a launch flag, so `close` first if the browser is
  already running.
- Sign in by copying session state: log in on dev with the auth profile,
  read the `CognitoIdentityServiceProvider*` localStorage entries into a
  Lisp variable through `eval --stdin`, open the local origin and set them
  the same way. Nothing is printed, and the auth profiles target fixed
  URLs.

## Handling tokens

- Pass any script that mentions tokens or `Bearer` with
  `"eval" "--stdin" :input`. RUN refuses token-like arguments.
- Map `network requests` results down to method, URL and status before
  returning them. The raw entries include Authorization and Cognito
  headers.
- Clear variables that held session state or mocked bodies when done.
