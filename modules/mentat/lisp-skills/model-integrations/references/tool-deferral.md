# Deferred tool loading

Keep a one-line catalog of tools in context and load full schemas only
when the model asks for them. Prefer a catalog the model loads by exact
name over search-based retrieval: retrievers miss tools in multi-tool
requests, and a missed exact name makes the agent conclude the tool does
not exist.

## Per provider

- **Anthropic Messages API (also via Bedrock's `/anthropic` endpoint):**
  send every tool, marking the deferred ones `defer_loading: true`. Add a
  custom `load_tools(names)` tool. Answer its call with a `tool_result`
  whose content is `[{"type": "tool_reference", "tool_name": NAME}, ...]`.
  The tool can be called on the next step. Check the model compatibility
  list in Anthropic's tool search docs.
- **OpenAI Responses API:** use client-executed search: a tool of
  `{"type": "tool_search", "execution": "client", "parameters": ...}`.
  Echo the `tool_search_call` item back, then add
  `{"type": "tool_search_output", "execution": "client", "call_id": ...,
  "status": "completed", "tools": [...]}`. Wrap the loaded function
  schemas (with `defer_loading: true`) in one
  `{"type": "namespace", "name": NS, "description": ..., "tools": [...]}`,
  and replay each later `function_call` to a loaded tool with
  `"namespace": NS`: the API rejects a replayed call to a tool missing
  from the top-level tools ("Missing namespace for function_call"), even
  though the model's own output item has `namespace: None`. The model
  then calls loaded tools with that namespace, and the cache still hits.
  Build loaded schemas with a converter that does not skip deferred
  tools, or the request tool list comes back empty.
  Before relying on hosted `tool_search`, check that input tokens drop: a
  proxy can accept it and still bill every deferred schema.
- **Gemini:** tool retrieval needs the Interactions API (`v1beta`), not
  `generateContent`. A client on `generateContent`, including Vertex
  `generate_content`, must send every tool until it migrates.

## Wiring it into an agent loop

- Choose the always-loaded set from production tool-call counts per
  turn (distinct turns, not calls), and keep client-supplied tools
  loaded. Defer the rest.
- Keep history provider-neutral: the executor answers `load_tools` with
  `{"loaded": [names]}`, and each adapter translates that result when it
  builds the request (tool_reference blocks, or tool_search_call plus
  tool_search_output). Drop names not deferred in the current request,
  because providers reject references to tools they were not sent.
- Place the Anthropic cache breakpoint on a non-deferred tool: sort
  deferred tools first, so the marked last tool is always rendered.
- Exempt `load_tools` results from tool-result clearing; clearing one
  unloads its tools mid-conversation.
- Read an adapter capability flag with a default, such as
  `getattr(adapter, "supports_tool_deferral", False)`: test doubles
  duck-type the adapter and fail on a new attribute.
- After unit tests pass, smoke-test each provider through the product's
  real adapter, not only the raw probe, with the full tool registry.
  Run the loop to the final text reply, past the step that replays the
  loaded tool's call and result: replaying the canonical history is
  where the translation breaks, and stopping right after the loaded
  call hides it. Print `usage` per step to check the cache at the same
  time. When the adapter wraps the error, print `repr(e.__cause__)` to
  see the provider's 400 message.

## Checking cost and the cache

- Token savings: call once with a large tool loaded, deferred, and
  absent, and compare `usage.input_tokens`.
- Cache: give a large prefix a cache breakpoint, load a tool, and check
  that the next call reads the whole prefix from cache
  (`cache_read_input_tokens` for Anthropic, `input_tokens_details.
  cached_tokens` for OpenAI). For OpenAI, send the first request twice
  with a fixed `prompt_cache_key` so the cache is warm before loading.
- Size the problem first: sum the serialized schema characters per tool
  (about 4 characters per token) to find the few tools that dominate.
