// A stand-in for the Not Diamond proxy and Anthropic behind it, for
// run-pi-tests.sh.  What it answers depends on words in the last message.
// Usage: node fake-anthropic.mjs LOG-FILE; prints its port.
import { appendFileSync } from "node:fs";
import http from "node:http";

const log = process.argv[2];
let n = 0;

function reply(body) {
	// For fixed Claude models Pi ends with an empty system message that carries
	// the effort level.
	const last = JSON.stringify(body.messages?.findLast((m) => m.role === "user")?.content ?? "");
	const tool = (name) => body.tools?.find((t) => t.name.endsWith(name))?.name;
	if (last.includes('"tool_result"')) {
		// The review's second step; anything else is simply done.
		return JSON.stringify(body.messages).includes("<findings>")
			? { text: 'One problem.\n<findings>[{"file":"app.py","line":1,"severity":"high","comment":"Why 1?"}]</findings>' }
			: { text: "All done." };
	}
	if (last.includes("Walk me through")) return { tool: tool("godel_add_comment"), input: { file: "app.py", start_line: 1, comment: "from pi" } };
	if (last.includes("<findings>")) return { tool: "read", input: { path: "app.py" } };
	if (last.includes("<commit>")) return { text: "<commit>Set x</commit><pr-title>Set x</pr-title><pr-body>It sets x.</pr-body>" };
	if (last.includes("write it a briefing")) return { text: "## Problem\nThe user wanted x." };
	if (last.includes("EDIT")) return { tool: "bash", input: { command: "echo 'x = 1' > app.py" } };
	return { text: `Reply to: ${last.slice(0, 60)}` };
}

const server = http.createServer((req, res) => {
	let raw = "";
	req.on("data", (d) => (raw += d));
	req.on("end", () => {
		if (req.url === "/stats") return res.end("{}");
		if (!req.url.startsWith("/v1/messages")) return res.writeHead(404).end("{}");
		const body = JSON.parse(raw);
		n++;
		appendFileSync(log, `${JSON.stringify({ session: req.headers["x-session-id"], key: req.headers["x-api-key"], model: body.model, tools: body.tools?.map((t) => t.name), messages: body.messages })}\n`);
		if (raw.includes("REFUSE")) {
			res.writeHead(401, { "content-type": "application/json" });
			return res.end(JSON.stringify({ type: "error", error: { type: "authentication_error", message: "invalid x-api-key" } }));
		}
		const answer = reply(body);
		const send = (type, data) => res.write(`event: ${type}\ndata: ${JSON.stringify({ type, ...data })}\n\n`);
		const usage = { input_tokens: 10, output_tokens: 1, cache_read_input_tokens: 0, cache_creation_input_tokens: 0 };
		res.writeHead(200, { "content-type": "text/event-stream" });
		send("message_start", { message: { id: `msg_${n}`, type: "message", role: "assistant", model: body.model, content: [], stop_reason: null, usage } });
		if (answer.tool) {
			send("content_block_start", { index: 0, content_block: { type: "tool_use", id: `toolu_${n}`, name: answer.tool, input: {} } });
			send("content_block_delta", { index: 0, delta: { type: "input_json_delta", partial_json: JSON.stringify(answer.input) } });
		} else {
			send("content_block_start", { index: 0, content_block: { type: "text", text: "" } });
			send("content_block_delta", { index: 0, delta: { type: "text_delta", text: answer.text } });
		}
		send("content_block_stop", { index: 0 });
		send("message_delta", { delta: { stop_reason: answer.tool ? "tool_use" : "end_turn" }, usage: { output_tokens: 5 } });
		send("message_stop", {});
		res.end();
	});
});
server.listen(0, "127.0.0.1", () => console.log(server.address().port));
