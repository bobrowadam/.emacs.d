# Deferred tool loading

Keep a one-line catalog in context and load schemas by exact name; search retrievers miss
tools and the agent then assumes they don't exist.

- Anthropic (also Bedrock /anthropic): send all tools, deferred ones with defer_loading:
true, plus load_tools(names) answered with tool_reference blocks. Check model compatibility.
- OpenAI Responses: client tool_search. Echo tool_search_call, add tool_search_output with
the loaded schemas wrapped in one namespace, and replay later function_calls with that
namespace, or the API rejects them. Use a converter that keeps deferred tools. Confirm input
tokens actually drop.
- Gemini: needs the Interactions API; generateContent clients send every tool.

Loop wiring:
- Pick always-loaded tools from production per-turn counts; keep client tools loaded.
- Store {"loaded": [names]} neutrally; adapters translate and drop names not deferred in this
request.
- Sort deferred tools first so the cache breakpoint lands on a rendered tool. Exempt
load_tools results from clearing.
- Read capability flags with a default; test doubles duck-type.
- Smoke-test each provider through the real adapter to the final reply, past the replayed
loaded call, printing usage per step and repr(e.__cause__).

Cost: compare input_tokens loaded, deferred and absent; verify cache reads after loading
(warm OpenAI with a fixed prompt_cache_key). Size schemas at ~4 characters per token.
