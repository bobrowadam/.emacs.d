// Run Mentat's SideSession against the isolated Pi: side.ts SRC CLI SESSION-FILE ID CWD MODEL -- PI-ARGS...
// SideSession rebuilds its child arguments from process.argv, as inside Pi.
const [src, cli, sessionFile, sessionId, cwd, model, sep, ...piArgs] = process.argv.slice(2);
if (sep !== "--") throw new Error("usage");
setTimeout(() => { console.log(JSON.stringify({ error: "timeout" })); process.exit(1); }, 60000).unref();
process.argv = [process.execPath, cli!, "--mode", "rpc", ...piArgs];
const { SideSession, sideQuestionPrompt } = await import(`${src}/src/mentat-side-session.ts`);
const { runPiCallback } = await import(`${src}/src/mentat-pi-effect.ts`);
const origin = { sessionFile, sessionId, cwd, model, thinking: undefined };
const session = await runPiCallback(SideSession.open(origin));
const answer = await runPiCallback(session.ask(sideQuestionPrompt("What did we discuss?")));
const file = await runPiCallback(session.close);
console.log(JSON.stringify({ answer, file }));
