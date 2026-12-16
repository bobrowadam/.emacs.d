# Testing a model-scored retrieval offline

For ranking stored chat turns, such as compacted messages, with OpenAI
Decisions (`/v1/decisions`, `gpt-6-luna`) before any agent run.

## Script shape

- Score every candidate turn. Do not port Mentat's word-overlap shortlist of
  12: on Hebrew chats it drops the source turn most of the time, and scoring
  every turn costs about 1¢ per search.
- Render each candidate as the search tool would show it, then cut it to a
  fixed number of characters, keeping the head and the tail. Print a few
  cut turns before scoring: a rendered turn usually ends in its tool-call
  lines, so the tail can be all tool noise while the reply's conclusions in
  the middle are cut out. Dropping the tool-call lines does not fix this:
  it only moves the window, and ranks swing either way.
- User messages are not length-capped, and pasted emails or contracts run
  past 30,000 characters, so a fact in the middle of one never reaches the
  scorer. Before reading a big rank swing as a signal, check whether the
  probe's fact lies inside the scored window. Split long messages into
  cut-sized chunks scored as separate candidates, capped at about 25 per
  message with evenly spaced windows beyond that; chunks don't displace
  other candidates, since every candidate is scored. Return the chosen
  chunks, after a short head of their turn's request, rather than a
  head-and-tail render of the turn, and keep drafted tool-call arguments
  in the chunks: a fact inside a capped argument is invisible to both
  rankings.
- Compare the scorer against keyword ranking over the same chunks before
  adopting it. Chunking, not the model, fixed most failures: keyword
  ranking over chunks scored as well as Decisions at no per-search cost.
- Send batches of 6 turns, one `predicate` question per turn, all batches of
  a search in parallel. Retry 429 and 5xx a few times with backoff: the API
  returns occasional 503s.
- Read `answers[].probability`; record `usage` and each request's wall time.
- Make the cut, the questions and the policy environment switches, so one
  script compares variants on the same probes.

## Setup that ranked best

- **Policy:** neutral. Drop Mentat's "Topic overlap and background
  information are not enough" and "Prefer retrieving nothing": they suit an
  automatic gate, not a search the agent asked for, and pushed sources down.
- **Questions:** relevance only. The "missing from context" question doubles
  tokens and adds little when the state is thin.
- **Cut:** 2,000 characters costs about the same tokens per search as 650
  with both questions.
- **State:** `user_request` plus the last 1,200 characters of the compacted
  record. Passing the whole record made ranks worse: the model discounts
  turns the record summarizes, though only their cut version is in context.
  In production, put the user's latest message and the agent's query in
  `user_request`.

## Measuring

- Scores are deterministic: one run per variant is enough, and differences
  between variants come from the setup.
- Report, per probe, the rank of the source turn and of each known
  correction, for every variant side by side.
- Time searches with probes run one at a time and batches in parallel.
  Expect about 1–1.5 s per search regardless of chat size.
- Cost per search is the measured input tokens at the price in
  `services/research-py/research_py/core/llm/pricing.py`; no output tokens, and little caching
  because the shared state is short.
- When asked to explain the setup, show the request: endpoint and auth, the
  `input` state fields, the policy text, and the question text, verbatim.
- Guard the script's entry point with `if __name__ == "__main__"` so later
  scripts can import its loaders.

## After an agent run with the scorer

Agent answers on about a dozen probes swing by three or so between
identical runs, so a worse score does not show worse retrieval. Before
another paid run:

- Replay each probe's actual search queries, read from the run's tool
  calls, through the service's own search code with both rankings:
  subclass the client and override its fetch to return the stored messages,
  and select the keyword path with the service's ranking switch. Report
  whether the source turn and each known correction were among the turns
  returned within the budget, and whether the probe's fact text itself
  appears in the returned text: a returned turn can still show only a
  head and tail that omit it. Ranks alone don't settle it: the budget
  returns 10–25 turns.
- To run both rankings as agent evals in one job, switch the deployed
  service with `kubectl -n bradwell set env deploy/research-service
  NAME=value`, wait for the rollout, and unset it (`NAME-`) afterwards.
- If retrieval returned the facts and the answer still missed them, the
  cause is downstream, such as how many scattered turns came back; say so
  rather than blaming the ranker.
- Before blaming the scorer for slower turns, read its logged duration
  from the service and compare compaction start times with the earlier
  run: the local stack and Bedrock vary between runs.
