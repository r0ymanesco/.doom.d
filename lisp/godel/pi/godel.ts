/**
 * godel's extension for Pi.  godel loads it with `-e` into the sessions it
 * starts, and nowhere else.  See PI-PLAN.md and godel-pi.el.
 *
 * It does three things, each switched on by an environment variable:
 *   GODEL_HOOK + GODEL_SERVER  report what Pi is doing, through bin/godel-hook,
 *                              with the event names Claude Code's hooks use
 *   GODEL_INBOX                listen on this Unix socket; the text of each
 *                              connection becomes one user message
 *   GODEL_MCP_URL              offer the model godel's review tools, which run
 *                              in Emacs (walkthroughs only)
 *
 * A failure here must never disturb the session, so reporting is best effort.
 */
import { spawn } from "node:child_process";
import { rmSync } from "node:fs";
import { createServer, type Server } from "node:net";
import type { ExtensionAPI, ExtensionContext } from "@earendil-works/pi-coding-agent";

const REVIEW_TOOLS = ["godel_show_location", "godel_add_comment", "godel_list_comments"];

/** How long Pi's exit may wait for the last reports, in milliseconds. */
const EXIT_WAIT = 2000;

function textOf(content: unknown): string {
	if (typeof content === "string") return content;
	if (!Array.isArray(content)) return "";
	return content
		.filter((part) => part?.type === "text")
		.map((part) => part.text)
		.join("\n");
}

export default function godel(pi: ExtensionAPI) {
	const { GODEL_HOOK: hook, GODEL_SERVER: server, GODEL_INBOX: inbox, GODEL_MCP_URL: mcpUrl } = process.env;

	if (mcpUrl) {
		pi.registerMcpServer("emacs-tools", {
			url: mcpUrl,
			exposure: "hidden",
			toolExposure: Object.fromEntries(REVIEW_TOOLS.map((tool) => [tool, "direct" as const])),
		});
	}

	if (inbox) receive(pi, inbox);
	if (hook && server) report(pi, hook);
}

/** Turn each connection to the socket at PATH into a user message. */
function receive(pi: ExtensionAPI, path: string) {
	let listener: Server | undefined;

	pi.on("session_start", async () => {
		rmSync(path, { force: true }); // left behind by a session that was killed
		const next = createServer({ allowHalfOpen: true }, (connection) => {
			const chunks: Buffer[] = [];
			connection.on("data", (chunk) => chunks.push(chunk));
			connection.on("error", () => {});
			connection.on("end", () => {
				const text = Buffer.concat(chunks).toString("utf8");
				// Starts a turn now, or waits for the running one to finish.
				if (text.trim()) pi.sendUserMessage(text, { deliverAs: "followUp" });
				connection.end("ok\n");
			});
		});
		listener = next;
		await new Promise<void>((resolve) => {
			next.once("error", () => resolve());
			next.listen(path, () => resolve());
		});
	});

	pi.on("session_shutdown", async () => {
		const closing = listener;
		listener = undefined;
		if (closing) await new Promise<void>((resolve) => closing.close(() => resolve()));
	});
}

/** Report what Pi is doing by running HOOK, one report at a time, in order. */
function report(pi: ExtensionAPI, hook: string) {
	let queue: Promise<void> = Promise.resolve();

	const run = (event: string, payload: string) =>
		new Promise<void>((resolve) => {
			try {
				const child = spawn(hook, [event], { stdio: ["pipe", "ignore", "ignore"] });
				child.on("error", () => resolve());
				child.on("close", () => resolve());
				child.stdin.on("error", () => {});
				child.stdin.end(payload);
			} catch {
				resolve();
			}
		});

	const send = (event: string, ctx: ExtensionContext, data: Record<string, unknown> = {}) => {
		const payload = JSON.stringify({
			session_id: ctx.sessionManager.getSessionId(),
			cwd: ctx.cwd,
			...data,
		});
		queue = queue.then(() => run(event, payload));
	};

	const modelName = (model: { provider: string; id: string } | undefined) =>
		model && `${model.provider}/${model.id}`;

	// The last assistant message of the run: its text, or why it failed.
	let last: { text: string; error?: string } | undefined;
	let waiting = false;

	pi.on("session_start", (event, ctx) => {
		send("SessionStart", ctx, {
			source: event.reason,
			transcript_path: ctx.sessionManager.getSessionFile(),
			model: modelName(ctx.model),
			base_url: ctx.model?.baseUrl,
		});
	});

	pi.on("before_agent_start", (event, ctx) => {
		last = undefined;
		if (event.messageType === "user") send("UserPromptSubmit", ctx, { prompt: event.prompt });
	});

	pi.on("message_end", (event) => {
		const message = event.message;
		if (message.role !== "assistant") return;
		last = {
			text: textOf(message.content),
			error: message.stopReason === "error" ? message.errorMessage || "the model request failed" : undefined,
		};
	});

	pi.on("tool_execution_start", (event, ctx) => {
		send("PreToolUse", ctx, { tool_name: event.toolName, tool_input: event.args });
	});

	// Another extension is asking something.  Not while Pi is idle: then you
	// opened the dialog yourself, with a command.
	pi.on("ui_prompt_start", (event, ctx) => {
		if (ctx.isIdle()) return;
		waiting = true;
		send("Notification", ctx, { notification_type: "ui_prompt", message: event.title || "Pi is asking something" });
	});
	pi.on("ui_prompt_end", (_event, ctx) => {
		if (!waiting) return;
		waiting = false;
		send("PromptAnswered", ctx);
	});

	// Not agent_end: after that Pi may still retry, compact or go on with a
	// queued message.
	pi.on("agent_settled", (event, ctx) => {
		if (last?.error && !event.aborted) {
			send("Notification", ctx, { notification_type: "error", message: last.error });
		} else {
			send("Stop", ctx, { last_assistant_message: last?.text || (event.aborted ? "(interrupted)" : "") });
		}
	});

	pi.on("model_select", (event, ctx) => {
		send("PreModelSwitch", ctx, {
			from_model: modelName(event.previousModel),
			to_model: modelName(event.model),
		});
	});

	pi.on("session_shutdown", async (event, ctx) => {
		// For /new, /resume and /fork another session_start follows.
		if (event.reason === "quit") send("SessionEnd", ctx, { reason: event.reason });
		await Promise.race([queue, new Promise((resolve) => setTimeout(resolve, EXIT_WAIT).unref())]);
	});
}
