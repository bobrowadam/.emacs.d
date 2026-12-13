Bob also judges prompt variants by hand, for qualitative feel, in
the local web app. Give him a local-only prompt switch: variant
files in a folder beside the service's prompt, read fresh on every
turn so an edit needs no restart, chosen by a dev-only composer
picker that sends the name with each request, plus a dev-only
Regenerate button on the latest answer that reuses the chat
library's existing regenerate or retry path. Fall back to the
default prompt for an unknown or path-like name and log a warning.
To test a per-turn reminder, such as a short be-concise line,
read an optional NAME.reminder.txt beside the variant fresh each
turn and append it to the newest user message before the request
is built, reusing the code path that appends the reply-language
instruction. That keeps it out of stored history, so copies do
not pile up, and after the cache mark, so it costs only its own
tokens. Tool results follow it in a tool-calling turn, so repeat
it after each result, as the language instruction is, if it
proves useful there. Give the reminder file an extension the dev
file sync covers, or after each edit copy it in with
kubectl exec -i deploy/SERVICE -- sh -c 'cat > /app/PATH' < PATH
and diff the pod's copy: Skaffold
syncs only the globs it lists, such as .py and .md, so a .txt edit
silently leaves the old reminder running.

Log the chosen variant name, and any reminder text, at info on
every turn too: when Bob
asks for a review of his chat, read its turns from the local
database's message and text-part tables, and only that log tells
which prompt produced each answer; without it, ask him.
List variants through an API endpoint rather than a client-side
file glob, so new files appear without rebuilding the client. Keep
it out of PRs as a saved patch in the replay directory. Confirm it
end to end in the browser: send, switch variant, Regenerate, and
check the service log shows the variant arrived. For his test
chats, write plausible synthetic chats modeled on the production
case mix, never customer data. Drive a few turns on the regular
test account with agent-browser, sending each and waiting for the
stop button to vanish, then stop and give him the chat URL plus
next questions shaped for the variant: since Regenerate only
replaces the latest answer, include one that should get a short
answer, such as a single yes/no point, so over-answering shows.
The local stack's start task deletes the local namespace and
database, so reseed test chats and the test library after any
restart; references/test-documents.md says where the library's
files live and how to extend it.
When he asks for the full prompt a variant produces, render it in
the service pod with the service's own prompt-building function
for the test user, and save it to an owner-only file: per-user
catalogs, memory and checkpoints are appended to the variant file.
