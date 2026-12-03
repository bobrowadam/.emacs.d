// Drive an isolated Pi in RPC mode: rpc.mjs CWD -- PI-ARGS...
// Sends get_state, optionally one prompt (PROMPT env), get_messages, then exits.
// Prints one JSON summary line.
import { spawn } from "node:child_process";
import { createInterface } from "node:readline";

const [cwd, sep, ...args] = process.argv.slice(2);
if (sep !== "--") throw new Error("usage: rpc.mjs CWD -- ARGS");
const pi = process.env.PI_BIN;
const child = spawn(pi, ["--mode", "rpc", ...args], { cwd, stdio: ["pipe", "pipe", "pipe"] });
let stderr = "";
child.stderr.on("data", (d) => { stderr += d; });
const pending = new Map();
const events = [];
let settled;
createInterface({ input: child.stdout }).on("line", (line) => {
  let msg;
  try { msg = JSON.parse(line); } catch { events.push({ unparsed: line.slice(0, 200) }); return; }
  if (msg.type === "response" && pending.has(msg.id)) { pending.get(msg.id)(msg); pending.delete(msg.id); return; }
  if (msg.type === "extension_ui_request" && msg.method === "setStatus") events.push({ status: msg.statusKey, text: msg.statusText?.slice(0, 160) });
  else if (["auto_retry_start", "auto_retry_end", "agent_settled", "extension_error"].includes(msg.type)) events.push({ type: msg.type, ...(msg.errorMessage ? { error: msg.errorMessage.slice(0, 120) } : {}), ...(msg.error ? { error: String(msg.error).slice(0, 200) } : {}) });
  if (msg.type === "agent_settled" && settled) settled();
});
let n = 0;
const request = (type, extra = {}) => new Promise((resolve, reject) => {
  const id = `r${++n}`;
  pending.set(id, resolve);
  child.stdin.write(JSON.stringify({ id, type, ...extra }) + "\n");
  setTimeout(() => reject(new Error(`timeout ${type}; stderr: ${stderr.slice(-500)}`)), 20000);
});
const done = (out) => { console.log(JSON.stringify(out)); child.stdin.end(); setTimeout(() => process.exit(0), 3000).unref(); };
child.on("exit", (code) => { if (pending.size) { console.log(JSON.stringify({ exit: code, stderr: stderr.slice(-800) })); process.exit(1); } });
try {
  const state = (await request("get_state")).data;
  if (process.env.PROMPT) {
    const wait = new Promise((r) => { settled = r; });
    const response = await request("prompt", { message: process.env.PROMPT });
    if (!response.success) throw new Error(JSON.stringify(response));
    await wait;
  }
  const messages = (await request("get_messages")).data.messages;
  done({ sessionId: state.sessionId, sessionFile: state.sessionFile, model: state.model && `${state.model.provider}/${state.model.id}`, messages: messages.map((m) => `${m.role}:${typeof m.content === "string" ? m.content : (m.content ?? []).map((c) => c.text ?? c.type).join("")}`.slice(0, 60)), events, stderr: stderr.slice(-300) });
} catch (error) {
  console.log(JSON.stringify({ error: String(error), events }));
  child.kill();
  process.exit(1);
}
