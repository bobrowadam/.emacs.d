// Record provider responses and accept the side session's kernel-guest flag.
import { appendFileSync } from "node:fs";

export default function probe(pi: any): void {
  pi.registerFlag("mentat-kernel-guest", { type: "boolean", description: "test stand-in" });
  pi.on("after_provider_response", (event: any) => {
    if (process.env.PROBE_LOG)
      appendFileSync(process.env.PROBE_LOG, JSON.stringify({ status: event.status, h5: event.headers["anthropic-ratelimit-unified-5h-utilization"] }) + "\n");
  });
}
