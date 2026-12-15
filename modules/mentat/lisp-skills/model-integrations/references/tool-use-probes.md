# Tool-use probes

Use a tool-use probe to see how a model uses a candidate tool design, such as
a simpler search tool, before building it into a product. Give the model one
question and a hand-rolled tool loop, then watch the calls it makes.

## Before building a probe

- Inventory the product's existing tools first: for Bradwell, the agent
  registry (`webapp_agent/tools/registry.py`) and each package's
  `definitions.py`. A tool with the shape you want may already exist, such
  as a "grep-like" file search, and the useful experiment is then changing
  its interface, not adding a new tool.
- Check existing indexes before calling a case infeasible: query
  `pg_indexes` on prod (metadata only) and grep the migrations, such as for
  `gin_trgm_ops`. A trigram index can already make regex or substring
  search over a whole library practical.
- Tie the probe to the task's goal. When it turns into redesigning the
  agent's tools rather than fixing the task, say so and propose it as
  separate work, so the task's own fix isn't held up.

## Bob's setup

- Keep the system prompt to one line. Explain briefly in the tool description
  how the tool matches; do not tell the model how to search. The point is to
  see what the model tries on its own.
- Ask one realistic question about one file or library.
- Use dev or Gist-owned data. Reading customer text in production needs Bob's
  explicit approval.
- Use the product's own default model. For Bradwell this is `default_model`
  in research-py's `internal/settings.py`, called through Bedrock as
  `us.anthropic.<id>`.

## Loop in the Lisp kernel

1. Make a private temp directory (`mktemp -d`). Write each request there as
   JSON and call
   `aws bedrock-runtime converse --profile bradwell-dev --region us-east-1
   --cli-input-json file://DIR/req.json`. Parse the output with jzon.
2. Request keys: `modelId`, `system` (vector of `{"text": …}`), `messages`,
   `toolConfig.tools[].toolSpec` (`name`, `description`,
   `inputSchema.json`), and `inferenceConfig.maxTokens`.
3. Append the returned `output.message` to the messages unchanged. Answer
   every `toolUse` block in that message with one user message of
   `toolResult` blocks (`toolUseId`, `content: [{"text": …}]`), because the
   model often makes several calls in one round. Stop when a message has no
   `toolUse`, and cap the loop at about 10 rounds.
4. Run the tool's SQL with `postgres:select "dev"` inside one
   `postgres:with-tunnel`, because each bare select opens its own tunnel,
   which costs seconds. Render the model's inputs as SQL literals: double
   single quotes, and spell each character `postgres:select` rejects
   (backslash, semicolon, `-`, `/`, `*`) as `chr(n)` joined with `||`,
   because stripping them breaks regex patterns such as `\m` word
   boundaries. Wrap a call to the tool in `handler-case` and return
   "invalid pattern or timeout" to the model, so a bad regex doesn't end
   the loop.
5. Record each round's model time and text, and each call's input, hit count
   and tool time. Delete the temp directory afterward.

## SQL pitfalls on dev knowledge tables

- Dev `kb_*` tables may lack the stored `tsv_en` and `tsv_he` columns. Use
  the expressions from `KB_SEARCH_VECTORS` in common-py `knowledge.py`, such
  as `to_tsvector('english', content)`.
- Do not refer to a SELECT alias in WHERE. `postgres:select` reports only an
  "unclassified failure", so when a query fails, bisect it with small
  queries, such as a count, a single match and the column list.
- To pick a test file, group the largest dev library by
  `meta_data->>'file_id'` and `meta_data->>'file_name'`, ordered by passage
  count.

## Comparing tool designs

- Run each variant on the same question, file, model and one-line prompt.
- A strict AND across concepts per passage tends to return nothing,
  because legal concepts sit in different passages; the model then falls
  back to one concept with many synonyms.
- A grep-style tool (POSIX regex, matching passages in document order, the
  passage number, and a `context` size for the text around the first
  match) suits models: they write stems, `a|b` alternation that bundles
  several checks, and proximity patterns, and cite passage numbers.

## Report

- Rounds, number of calls, and the shapes of the inputs, such as strict AND
  versus a single concept with many synonyms, and how the model adapted
  after an empty result.
- Whether the answer is grounded in the returned passages, with one
  independent check.
- Total time, split into model time and tool time. On dev, tunnel and
  `psql` overhead dominates tool time, so it says nothing about production
  query latency.
- Caveats: a single run, the size of the data, and public forms the model
  may already know.
