# Probe which prefixes a prompt cache reuses

Use a fresh nonce at the start and a multi-thousand-token prefix. Read cached_tokens or
cache_read_input_tokens on: A base; B = A plus a message; C = A with its last few tokens
changed. Hit on B with miss on C means whole-request reuse only, so any dropped or rewritten
per-turn text misses every turn start. Confirm by replaying A's last message verbatim; rule
out routing with a fixed prompt_cache_key.

Bedrock OpenAI Responses (GPT-5.6+) works this way. Fix with "prompt_cache_breakpoint":
{"mode": "explicit"} on an input_text block (not Converse). Mark the newest user message's
persisted text before the per-turn block and the previous turn's too (short lookback).
instructions takes no breakpoint; send it as a marked developer message. Max four writes,
billed 1.25x.

Compare with the vendor's direct API using the product's key; a regional key's 401
incorrect_hostname names the base URL.

Effort changes: probe A, B at another effort and a same-effort control. Claude 5.5 on Bedrock
keeps the prefix; OpenAI gpt-6.x loses it, so pin effort per conversation there or accept one
uncached turn.
