import { homedir } from "node:os";
import { resolve, sep } from "node:path";

export function normalizePath(p: string, cwd: string): string {
	let expanded = p.trim();
	if (expanded === "~" || expanded.startsWith(`~${sep}`) || expanded.startsWith("~/")) {
		expanded = homedir() + expanded.slice(1);
	}
	return resolve(cwd, expanded);
}

export function shellQuote(s: string): string {
	return "'" + s.replace(/'/g, "'\\''") + "'";
}
