import type { ExtensionAPI, ExtensionContext } from "@earendil-works/pi-coding-agent";

const STATUS_KEY = "00.tps";  // display on first

export default function (pi: ExtensionAPI) {
	const updateTPSDisplay = function (ctx: ExtensionContext, tps: number | undefined) {
		if (tps) {
			ctx.ui.setStatus(STATUS_KEY, `⚡ ${tps.toFixed(1)} tok/s`);
		} else {
			ctx.ui.setStatus(STATUS_KEY, `⚡ ?`);
		}
	};

	pi.on("session_start", (_, ctx) => updateTPSDisplay(ctx, undefined));
	pi.on("session_tree", (_, ctx) => updateTPSDisplay(ctx, undefined));

	pi.on("message_end", async (event, ctx) => {
		const msg = event.message;
		if (msg.role !== "assistant") return;

		const durationMs = msg.durationMs;
		const outputTokens = msg.usage?.output;
		if (durationMs && outputTokens && outputTokens > 0) {
			const tps = (outputTokens / durationMs) * 1000;
			updateTPSDisplay(ctx, tps);
		} else {
			updateTPSDisplay(ctx, undefined);
		}
	});
}
