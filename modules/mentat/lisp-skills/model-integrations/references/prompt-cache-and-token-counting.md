# Prompt-cache reuse and input-token counting

Use when a cache hit rate or a token estimate looks wrong for one model
family behind a proxy such as Bedrock.

## Probing which prefixes a cache reuses

Send three requests with a fresh nonce at the start of the instructions,
so no earlier run warms the cache, and a prefix of several thousand
tokens. Read `input_tokens_details.cached_tokens` (OpenAI) or
`cache_read_input_tokens` (Anthropic) on each:

1. A: the base request.
2. B: A plus an appended message (an in-turn extension).
3. C: the same long prefix as A, but changed in A's last few tokens, such
   as a per-turn context block dropped or rewritten (the next turn).

A hit on B with a miss on C means the cache only reuses whole earlier
requests, not their prefixes at block boundaries. Any per-turn text that
a later turn drops or rewrites then makes every turn start miss, even
when the instructions and tools are unchanged. Confirm a fix by sending C
again with A's last message replayed verbatim. Also test the same
instructions with a different first message, and a fixed
`prompt_cache_key`, so routing is ruled out.

Bedrock's OpenAI Responses surface behaved this way for gpt-6.x models:
only strict extensions read the cache, and `prompt_cache_key` changed
nothing. Anthropic models with explicit `cache_control` breakpoints do
not have this problem, so compare model families before blaming the
prompt.

## Checking a token counter or estimate

- Call the provider's count endpoint with raw HTTP once and read the body.
  A proxy can answer 200 with an error body (Bedrock's OpenAI surface
  returned `UnknownOperationException` for `/responses/input_tokens/count`),
  which the SDK reports as `input_tokens=None` rather than an error.
- Compare a character estimate with the real `usage.input_tokens` from one
  cheap call (`max_output_tokens=16`, low reasoning) using the product's
  real tool definitions, once with non-English content and once with
  English.
- Serialize with `json.dumps(..., ensure_ascii=False)` for character
  estimates: the default escapes each non-ASCII character as six
  characters, which doubles the estimate for Hebrew and similar scripts.
- To measure real content without sending customer data to a model, export
  the text with the database skill's file export into an owner-only
  directory and count it locally with `uvx --with tiktoken python -I`
  (`o200k_base` for current OpenAI models). Delete the export afterwards.

## Running probes against a service's settings

Importing a service package to reuse its adapters can run settings
validation. Pass the probe's key under a name the settings don't read
(not `BEDROCK_API_KEY`), so a half-configured provider pair doesn't fail
validation, and set the service's other required variables to dummy
values in the script.
