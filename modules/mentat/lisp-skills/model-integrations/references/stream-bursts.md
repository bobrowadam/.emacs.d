# Locate end-of-stream bursts and buffering

1. Per send, timestamp first nonempty answer delta, first rendered nonempty node and
completion with a fresh monotonic timer. Bypass typing animation in local evals.
2. Compare spans and delta counts at SDK, server SSE and browser for the same turn using
local elapsed times.
3. In a standalone probe wrap the HTTPX response stream to timestamp chunks, with
Accept-Encoding identity; assign each data: line its completing read. A burst at HTTP rules
out SDK parsing only.
4. Compare a canned tool exchange vs inline evidence vs tool history plus a new request,
three interleaved pairs. Keep inline evidence synthetic.
5. Separate model from proxy: same endpoint across generations, then fixed model across
routes with verified IDs; use another family as control.
6. Count samples only with response.completed or message_stop and text; HTTP 200 can carry
SSE errors. eager_input_streaming streams tool args only.

Buffering: replay ~20, 60, 180 words plus one well past ~2,100 characters, three times each.
Count characters in the first 250 ms after first text. Report first text to completion and
text spans by length.
