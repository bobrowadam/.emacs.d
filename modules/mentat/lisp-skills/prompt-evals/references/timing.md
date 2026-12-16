# Trace research turns and cache behavior

Check ledger and child reports first. By session ID compare webapp_agent_model_stream_timing
duration, first_content_ms, tool_call_executed, mode, first text, end and output tokens.
Check buffering and hidden reasoning. Rerun local stalls separately; verify production share.
Use traces-* research-service spans webapp_agent_send_message, webapp_agent_model_call and
tool:NAME (ns) grouped by name and trace_id. Tools parent to turn not round; keyword arrays
sort and dedupe.

For cache placement compare first calls of two turns without opening documents (changes
tools). Expect increased cached reads on second. Use service .venv/bin/python in pod. Follow
failures by request ID across services before judging prompt.
