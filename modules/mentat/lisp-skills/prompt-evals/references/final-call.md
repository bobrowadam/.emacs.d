# Compare wording on frozen final requests

From research-py read evals/final_call README. uv run scripts/final_call_eval.py run REF
--name N then compare BASE CAND. Use isolated variant refs, CI dummy settings and project
endpoint configuration in child only. Three repeats. Swap current main prompt, not captured
one. Apply reminder to newest actual user message, not trailing tool results. Disable tool
choice for wording; track auto calls separately. Move no_answer cases to first-call tests.

Use results.jsonl with case, repeat, status and answer. Compare main, prior and candidate for
median words, lists, ending questions, target paragraphs and single issues. Read target and
worst cases first. Pairwise judge lacks tool results and can mistake extras for essentials.
Neutral cleanup stays within variance without preference.
