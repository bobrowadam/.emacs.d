// Mock Anthropic Messages endpoint: mock-anthropic.mjs [PORT]
// With MOCK_FAIL_FIRST=1 the first request gets 429; other requests stream a
// short reply.  Both carry unified rate-limit headers.  Prints the bound port.
import http from "node:http";

const port = Number(process.argv[2] ?? 0);
let count = 0;
const sse = (event, data) => `event: ${event}\ndata: ${JSON.stringify(data)}\n\n`;

const server = http.createServer((req, res) => {
  let body = "";
  req.on("data", (c) => { body += c; });
  req.on("end", () => {
    count += 1;
    if (process.env.MOCK_FAIL_FIRST === "1" && count === 1) {
      res.writeHead(429, {
        "content-type": "application/json",
        "retry-after": "0",
        "anthropic-ratelimit-unified-5h-utilization": "0.97",
        "anthropic-ratelimit-unified-5h-reset": "1890000000",
      });
      res.end(JSON.stringify({ type: "error", error: { type: "rate_limit_error", message: "mock rate limit" } }));
      return;
    }
    res.writeHead(200, {
      "content-type": "text/event-stream",
      "anthropic-ratelimit-unified-5h-utilization": "0.42",
      "anthropic-ratelimit-unified-5h-reset": "1890000000",
      "anthropic-ratelimit-unified-7d-utilization": "0.11",
    });
    const id = `msg_mock_${count}`;
    res.write(sse("message_start", { type: "message_start", message: { id, type: "message", role: "assistant", model: "claude-haiku-5-5", content: [], stop_reason: null, usage: { input_tokens: 5, output_tokens: 1 } } }));
    res.write(sse("content_block_start", { type: "content_block_start", index: 0, content_block: { type: "text", text: "" } }));
    res.write(sse("content_block_delta", { type: "content_block_delta", index: 0, delta: { type: "text_delta", text: `mock reply ${count}` } }));
    res.write(sse("content_block_stop", { type: "content_block_stop", index: 0 }));
    res.write(sse("message_delta", { type: "message_delta", delta: { stop_reason: "end_turn" }, usage: { output_tokens: 3 } }));
    res.write(sse("message_stop", { type: "message_stop" }));
    res.end();
  });
});
server.listen(port, "127.0.0.1", () => process.stdout.write(`listening ${server.address().port}\n`));
