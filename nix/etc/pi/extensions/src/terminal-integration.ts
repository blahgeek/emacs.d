import type { ExtensionAPI, ExtensionContext } from "@earendil-works/pi-coding-agent";
import { hostname } from "node:os";
import { pathToFileURL } from "node:url";

const MAX_PROMPT_LENGTH = 50;

function branchState(ctx: ExtensionContext): { turnCount: number; lastPrompt: string } {
	let turnCount = 0;
	let lastPrompt = "";

	for (const entry of ctx.sessionManager.getBranch()) {
		if (entry.type !== "message") continue;

		if (entry.message.role === "assistant") {
			turnCount++;
		} else if (entry.message.role === "user") {
			const content = entry.message.content;
			lastPrompt =
				typeof content === "string"
					? content
					: content
							.filter((part) => part.type === "text")
							.map((part) => part.text)
							.join(" ");
		}
	}

	return { turnCount, lastPrompt };
}

function titlePrompt(prompt: string): string {
	const singleLine = prompt
		.replace(/[\x00-\x1f\x7f-\x9f]+/g, " ")
		.replace(/\s+/g, " ")
		.trim();
	return Array.from(singleLine).slice(0, MAX_PROMPT_LENGTH).join("");
}

export default function (pi: ExtensionAPI) {
	// input and turn_start both fire before the new user message reaches the branch.
	// Cache only the prompt; turn count and running state are derived per event.
	let lastPrompt = "";

	function updateTitle(ctx: ExtensionContext, running: boolean, turnCount = branchState(ctx).turnCount) {
		if (ctx.mode !== "tui") return;
		const status = running ? "running" : "idle";
		ctx.ui.setTitle(`π - [${turnCount}] ${status} - ${titlePrompt(lastPrompt)}`);
	}

	pi.on("session_start", (_event, ctx) => {
		lastPrompt = branchState(ctx).lastPrompt;

		if (ctx.mode === "tui") {
			const { pathname } = pathToFileURL(ctx.cwd);
			const uri = `file://${hostname()}${pathname}`;
			process.stdout.write(`\x1b]7;${uri}\x1b\\`);
		}

		// The TUI applies its default title after session_start handlers finish.
		// Defer until that startup/resume/reload pass has completed.
		setImmediate(() => updateTitle(ctx, false));
	});

	pi.on("session_tree", (_event, ctx) => {
		lastPrompt = branchState(ctx).lastPrompt;
		updateTitle(ctx, false);
	});

	pi.on("input", (event, ctx) => {
		lastPrompt = event.text;
		updateTitle(ctx, !ctx.isIdle());
		return { action: "continue" };
	});

	pi.on("before_agent_start", (_event, ctx) => {
		updateTitle(ctx, true);
	});

	pi.on("turn_start", (_event, ctx) => {
		updateTitle(ctx, true, branchState(ctx).turnCount + 1);
	});

	pi.on("agent_settled", (_event, ctx) => {
		updateTitle(ctx, false);
	});

	pi.on("session_shutdown", (_event, ctx) => {
		updateTitle(ctx, false);
	});
}

