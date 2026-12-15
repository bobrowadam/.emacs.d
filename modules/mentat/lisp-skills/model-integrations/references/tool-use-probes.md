# Tool-use probes

Use a tool-use probe to see how a model uses a candidate tool design, such as
a simpler search tool, before building it into a product. Give the model one
question and a hand-rolled tool loop, then watch the calls it makes.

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
   single quotes, and strip semicolons, backslashes and comment markers,
   which `postgres:select` rejects.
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
