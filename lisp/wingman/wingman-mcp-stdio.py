#!/usr/bin/env python3
"""Connect an MCP client on stdio to Wingman in a running Emacs.

The bridge outlives the connection: it offers the tools of Emacs while
`wingman-mode' is on, none while it is off, and tells the client when
that changes.

With --call TOOL JSON, call one tool, print the result and exit.
With --hook, act as a PreToolUse hook, which refuses the agent's
built-in tools while `wingman-mode' is on.
"""
import argparse
import json
import os
import socket
import sys
import threading
import time

INSTRUCTIONS = """\
The user can switch on wingman-mode in their Emacs.  Then the emacs_* tools are available, and you are pair programming inside their running Emacs: they watch, learn from what you do, and step in at any time.  While these tools are missing or report that the mode is off, work as usual with your own tools.

While they are available:
- They replace all your other tools for work in the project:
  - Read files with emacs_read_buffer.  NEVER with cat, sed -n, head or tail in a shell: the user would see a dump instead of the file, and you would miss unsaved changes.  Such commands are refused.  To read several places, make several calls.
  - Search with emacs_search, not with grep or rg in a shell.
  - Change files with emacs_edit_buffer, never through the shell.
  - emacs_shell_enter is only for running programs: tests, builds, git and the like.  Do not chain unrelated commands.  Only files outside the project, which emacs_read_buffer refuses, may be read there.
  This takes precedence over habits and over other instructions about how to read or search files.
- When the user says "here" or "this error", call emacs_snapshot first: it holds what they were looking at when they turned to you.
- `reason` is shown to the user as you act.  Say in one short sentence, in their language, what you want to find out or achieve.
- Work in small steps.  Write a logical piece, then check diagnostics or run a test, and let that decide the next step.
- Results may end with what the user did meanwhile.  It takes precedence over your plan.  Never undo it.
- If a call was not executed because the user paused, rejected or took over, do not look for a way around it."""

OFF = "wingman-mode is off in Emacs.  Use your own tools."


def connect(path):
    """Return a connection to Emacs, or None if wingman-mode is off."""
    sock = socket.socket(socket.AF_UNIX)
    try:
        sock.connect(path)
    except OSError:
        sock.close()
        return None
    return sock


def encode(message):
    return json.dumps({"jsonrpc": "2.0", **message}).encode() + b"\n"


# Emacs shows the agent only the project it was started in.
HELLO = encode({"method": "wingman/hello", "params": {"cwd": os.getcwd()}})


def hook(path):
    """Refuse a built-in tool if Emacs should do its work.

    Claude Code and Codex share one format, Antigravity has its own.
    Printing nothing leaves the decision to the agent.
    """
    event = json.load(sys.stdin)
    antigravity = "toolCall" in event
    given = (event["toolCall"].get("args") if antigravity else event.get("tool_input")) or {}
    file = next((given[key] for key in ("file_path", "notebook_path", "AbsolutePath", "TargetFile",
                                        "DirectoryPath", "SearchPath") if given.get(key)), None)
    if file:
        # Emacs would not open files outside the project.
        cwd = event.get("cwd") or os.getcwd()
        project = os.path.realpath(os.environ.get("CLAUDE_PROJECT_DIR") or cwd)
        if os.path.commonpath([project, os.path.realpath(os.path.join(cwd, file))]) != project:
            return
    if not connect(path):
        return
    reason = ("wingman-mode is on: the user wants to watch in Emacs.  Use the emacs_* tools of the "
              "MCP server wingman instead (load them first if they are deferred): emacs_read_buffer to "
              "read, emacs_search to search, emacs_edit_buffer to edit, and emacs_shell_enter only to "
              "run programs, not cat or sed.")
    print(json.dumps({"decision": "deny", "reason": reason} if antigravity else {
        "hookSpecificOutput": {"hookEventName": "PreToolUse", "permissionDecision": "deny",
                               "permissionDecisionReason": reason}}))


def call_once(path, name, arguments):
    sock = connect(path)
    if not sock:
        sys.exit(OFF)
    text = sys.stdin.read() if arguments == "-" else arguments
    sock.sendall(HELLO + encode({"id": 1, "method": "tools/call", "params": {
        "name": name, "arguments": json.loads(text)}}))
    line = sock.makefile("rb").readline()
    if not line:
        sys.exit("Emacs closed the connection")
    result = json.loads(line)["result"]
    print("\n".join(part["text"] for part in result["content"]))
    sys.exit(1 if result["isError"] else 0)


class Bridge:
    def __init__(self, path):
        self.path = path
        self.sock = None
        self.pending = {}  # Requests which Emacs has not answered: id -> method.
        self.ready = False  # The client may be sent notifications.
        self.lock = threading.RLock()

    def reply(self, message):
        with self.lock:
            sys.stdout.buffer.write(encode(message))
            sys.stdout.buffer.flush()

    def tools_changed(self):
        if self.ready:
            self.reply({"method": "notifications/tools/list_changed"})

    def attach(self):
        """Connect if wingman-mode is on, and return whether it did."""
        sock = connect(self.path)
        if sock:
            sock.sendall(HELLO)
            self.sock = sock
            threading.Thread(target=self.from_emacs, args=(sock,), daemon=True).start()
        return bool(sock)

    def from_emacs(self, sock):
        try:
            for line in sock.makefile("rb"):
                message = json.loads(line)
                with self.lock:
                    self.pending.pop(message.get("id"), None)
                self.reply(message)
        except OSError:
            pass
        with self.lock:
            self.sock = None
            lost, self.pending = self.pending, {}
        for id, method in lost.items():
            self.offline(id, method)
        self.tools_changed()

    def offline(self, id, method):
        if method == "tools/list":
            self.reply({"id": id, "result": {"tools": []}})
        else:
            self.reply({"id": id, "result": {
                "content": [{"type": "text", "text": OFF}], "isError": True}})

    def watch(self):
        while True:
            time.sleep(1)
            if not self.sock and self.attach():
                self.tools_changed()

    def from_client(self, message):
        id, method = message.get("id"), message.get("method")
        if method == "initialize":
            self.reply({"id": id, "result": {
                "protocolVersion": message["params"].get("protocolVersion", "2025-06-18"),
                "capabilities": {"tools": {"listChanged": True}},
                "serverInfo": {"name": "wingman", "version": "0.2"},
                "instructions": INSTRUCTIONS}})
        elif method == "notifications/initialized":
            self.ready = True
        elif method == "ping":
            self.reply({"id": id, "result": {}})
        elif method in ("tools/list", "tools/call"):
            with self.lock:
                sock = self.sock
                if sock:
                    self.pending[id] = method
            if not sock:
                self.offline(id, method)
                return
            try:
                sock.sendall(encode(message))
            except OSError:
                pass  # from_emacs notices, and answers what is pending.
        elif method == "notifications/cancelled":
            if self.sock:
                try:
                    self.sock.sendall(encode(message))
                except OSError:
                    pass
        elif id is not None and method:
            self.reply({"id": id, "error": {"code": -32601, "message": "Method not found"}})

    def run(self):
        self.attach()
        threading.Thread(target=self.watch, daemon=True).start()
        for line in sys.stdin.buffer:
            if line.strip():
                self.from_client(json.loads(line))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--socket", required=True)
    parser.add_argument("--call", nargs=2, metavar=("TOOL", "JSON"))
    parser.add_argument("--hook", action="store_true")
    args = parser.parse_args()
    if args.hook:
        hook(args.socket)
    elif args.call:
        call_once(args.socket, *args.call)
    else:
        Bridge(args.socket).run()
