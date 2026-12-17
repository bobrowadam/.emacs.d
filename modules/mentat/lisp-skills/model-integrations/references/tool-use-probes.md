# Tool-use probes

Watch how a model uses a candidate tool design before building it.

Before: inventory existing tools (Bradwell registry.py and definitions.py) and indexes (prod
pg_indexes metadata, migrations such as gin_trgm_ops). If the probe turns into a tool
redesign, propose it as separate work.

Setup: one-line system prompt; describe matching in the tool, not how to search. One
realistic question. Dev or Gist-owned data; prod customer text needs Bob's approval. Use the
product's default model (research-py settings default_model, Bedrock us.anthropic.<id>).

Loop: in a mktemp -d dir, call aws bedrock-runtime converse --profile bradwell-dev --region
us-east-1 --cli-input-json. Append output.message unchanged; answer every toolUse in one
toolResult message; stop without toolUse, cap ~10 rounds. Run SQL inside one
postgres:with-tunnel. Quote inputs as SQL literals, spelling rejected characters as chr(n);
return "invalid pattern or timeout" from handler-case. Record model and tool time per round,
then delete the dir.

SQL: dev kb_* may lack tsv columns (use KB_SEARCH_VECTORS expressions). No SELECT aliases in
WHERE; bisect unclassified failures.

Findings: strict AND across concepts returns nothing; grep-style regex with passage numbers
and context suits models. Report rounds, input shapes, grounding with one independent check,
model vs tool time (dev overhead dominates) and caveats.
