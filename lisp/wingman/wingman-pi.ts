/** Make pi follow `wingman-mode': see wingman-agents.el. */

import { connect } from "node:net";
import { realpathSync } from "node:fs";
import { dirname, join, relative, resolve } from "node:path";
import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

const socket = process.env.WINGMAN_SOCKET;
const builtin = new Set(["bash", "read", "edit", "write", "grep", "find", "ls"]);

function modeIsOn(): Promise<boolean> {
  return new Promise((done) => {
    const probe = connect(socket!);
    probe.once("connect", () => { probe.destroy(); done(true); });
    probe.once("error", () => done(false));
  });
}

function real(path: string): string {
  try {
    return realpathSync(path);
  } catch {
    // A new file: its directory may still be a link.
    return join(dirname(path) === path ? path : real(dirname(path)), path.slice(dirname(path).length));
  }
}

export default function (pi: ExtensionAPI) {
  if (!socket) return;
  pi.registerMcpServer("wingman", {
    command: "python3",
    args: [join(import.meta.dirname, "wingman-mcp-stdio.py"), "--socket", socket],
    exposure: "direct",
    description: "Pair programming inside the user's Emacs; has tools only while wingman-mode is on",
  });
  pi.on("tool_call", async (event, ctx) => {
    if (!builtin.has(event.toolName)) return;
    const path = (event.input as { path?: string }).path;
    // Emacs would not open files outside the project.
    if (path && relative(real(ctx.cwd), real(resolve(ctx.cwd, path))).startsWith("..")) return;
    if (await modeIsOn()) {
      return {
        block: true,
        reason: "wingman-mode is on: the user wants to watch in Emacs.  Use the mcp__wingman__emacs_* tools instead.",
      };
    }
  });
}
