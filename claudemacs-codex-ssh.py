"""Connect a local Codex TUI to a Windows daemon through MSYS2 and SSH."""

import asyncio
import json
import os
from pathlib import PureWindowsPath
import re
import shlex
import shutil
import signal
import socket
import sys
import tempfile
from urllib.parse import unquote

if os.name != "posix" or sys.version_info < (3, 9):
    sys.exit("The local client needs Python 3.9+ on a Unix system with Unix sockets.")

try:
    import websockets
    if int(websockets.__version__.split(".")[0]) < 15:
        raise ImportError
    from websockets.asyncio.client import connect
    from websockets.asyncio.server import unix_serve
    from websockets.exceptions import ConnectionClosed
except ImportError:
    sys.exit(f"Install websockets>=15 for {sys.executable}.")


class SkillPaths:
    """Adapt only skills/list metadata for a Unix TUI (openai/codex#61085)."""

    def __init__(self):
        self.original = {}

    def display_path(self, path):
        if not isinstance(path, str):
            return path
        native = PureWindowsPath(path)
        if not native.is_absolute() or path.startswith("/"):
            return path
        # A synthetic absolute name, not a file on the client. Keep the
        # original spelling (including drive/UNC prefixes) for round trips.
        name = "/__codex_windows__/" + path.replace("\\", "/").lstrip("/")
        self.original[name] = path
        return name

    def listing(self, result):
        for group in result.get("data", []):
            # cwd is the lookup key used by the TUI. Keep its native spelling.
            for item in (group.get("skills") or []) + (group.get("errors") or []):
                if "path" in item:
                    item["path"] = self.display_path(item["path"])
                interface = item.get("interface") or {}
                for key in ("iconSmall", "iconLarge"):
                    if key in interface:
                        interface[key] = self.display_path(interface[key])

    def restore(self, request):
        method = request.get("method")
        params = request.get("params") or {}
        if method == "skills/config/write":
            items = [params]
        elif method in ("turn/start", "turn/steer"):
            items = [i for i in (params.get("input") or []) if i.get("type") == "skill"]
        else:
            return False
        changed = False
        for item in items:
            if item.get("path") in self.original:
                item["path"] = self.original[item["path"]]
                changed = True
        return changed


class ImageFeed:
    """Publish only project-relative image names, newest first, to one Emacs buffer."""

    # Markdown images, including <paths with spaces>, escaped parentheses and titles.
    markdown = re.compile(
        r'!\[[^\]\n]*\]\([ \t]*(?:<([^>\n]+)>|'
        r'((?:[^\s()<>\\]|\\[()]|\\(?![()])|\([^()\s]*\))+\.png))'
        r'(?:\s+["\x27][^"\x27\n]*["\x27])?\s*\)', re.I)

    def __init__(self, directory, root):
        self.directory = directory
        self.root = PureWindowsPath(root)
        self.thread = None
        self.paths = []
        self.revision = 0

    def relative(self, name):
        if not isinstance(name, str) or not name or len(name) > 1024:
            return None
        path = PureWindowsPath(name)
        if path.is_absolute():
            if not path.is_relative_to(self.root):
                return None
            path = path.relative_to(self.root)
        if (path.anchor or '..' in path.parts or path.suffix.lower() != '.png'
                or any(c == ':' or not c.isprintable() for c in str(path))):
            return None
        return path.as_posix()

    def names(self, item):
        kind = item.get("type")
        if kind == "imageView":
            yield item.get("path")
        elif kind == "imageGeneration":
            yield item.get("savedPath")
        elif kind == "agentMessage":
            for match in self.markdown.finditer(item.get("text") or ""):
                name = unquote(match[1] or match[2])
                name = re.sub(r"^file:///(?=[a-z]:/)", "", name, flags=re.I)
                yield name.replace(r"\(", "(").replace(r"\)", ")")

    def update(self, items, *, reset=False, older=False):
        names = (name for item in items for name in self.names(item))
        found = list(filter(None, map(self.relative, names)))
        if not found and not reset:
            return
        previous = [] if reset else self.paths
        paths = list(reversed(found))
        paths = list(dict.fromkeys(previous + paths if older else paths + previous))[:64]
        if older and paths == previous:
            return
        if not older or not previous:
            self.revision += 1
        self.paths = paths
        # Atomic replacement coalesces bursts. Never persist transcript text.
        dest = os.path.join(self.directory, "images.json")
        with open(dest + ".tmp", "w", encoding="utf-8") as out:
            json.dump({"paths": paths, "revision": self.revision}, out)
        os.replace(dest + ".tmp", dest)

    def show_thread(self, result):
        thread = result["thread"]
        self.thread = thread["id"]
        turns = thread.get("turns", [])
        self.update((item for turn in turns for item in turn["items"]), reset=True)

    def observe(self, msg, upstream, requests):
        method, key = msg.get("method"), msg.get("id")
        params = msg.get("params") or {}
        if upstream:
            if key is not None and method in (
                    "thread/start", "thread/resume", "thread/fork", "thread/read",
                    "thread/turns/list", "thread/items/list"):
                requests[key] = (method, params.get("threadId"), params.get("sortDirection"))
        elif method == "item/completed":
            if self.thread and params.get("threadId") == self.thread:
                self.update([params["item"]])
        elif not method and key in requests:
            action, thread, order = requests.pop(key)
            result = msg.get("result")
            if not result:
                return
            if action in ("thread/start", "thread/resume", "thread/fork"):
                self.show_thread(result)
            elif self.thread and thread == self.thread:
                if action == "thread/read":
                    rows = result["thread"]["turns"]
                else:
                    rows = result["data"]
                    if order == "desc":
                        rows = reversed(rows)
                self.update((item for row in rows for item in
                             ([row["item"]] if "item" in row else row["items"])), older=True)


async def forward(source, destination, paths, pending, upstream, images=None, requests=None):
    async for raw in source:
        # Preserve every other message verbatim, including tool output.
        if isinstance(raw, str) and (upstream or pending or
                                     (images and (requests or "item/completed" in raw))):
            msg = json.loads(raw)
            if isinstance(msg, dict):
                if images:
                    try:
                        images.observe(msg, upstream, requests)
                    except (OSError, TypeError, ValueError, KeyError, AttributeError):
                        # Optional previews must never interrupt a live Codex connection.
                        pass
                key = msg.get("id")
                if upstream:
                    if msg.get("method") == "skills/list" and key is not None:
                        pending.add(key)
                    elif paths.restore(msg):
                        raw = json.dumps(msg)
                elif key in pending and "method" not in msg:
                    pending.remove(key)
                    if isinstance(msg.get("result"), dict):
                        paths.listing(msg["result"])
                        raw = json.dumps(msg)
        await destination.send(raw)


async def relay(client, command, paths, images):
    # A socket pair carries the official proxy's WebSocket bytes over stdio.
    # No TCP ports are opened on either machine.
    local, child = socket.socketpair()
    with child:
        ssh = await asyncio.create_subprocess_exec(*command, stdin=child, stdout=child)
    try:
        async with connect("ws://localhost/", sock=local, proxy=None,
                           compression=None, max_size=None, close_timeout=1) as server:
            pending = set()
            requests = {}
            tasks = [asyncio.create_task(forward(client, server, paths, pending, True, images, requests)),
                     asyncio.create_task(forward(server, client, paths, pending, False, images, requests))]
            try:
                await asyncio.wait(tasks, return_when=asyncio.FIRST_COMPLETED)
            finally:
                for task in tasks:
                    task.cancel()
                for result in await asyncio.gather(*tasks, return_exceptions=True):
                    if isinstance(result, Exception) and not isinstance(result, ConnectionClosed):
                        raise result
    finally:
        local.close()
        if ssh.returncode is None:
            ssh.terminate()
        await ssh.wait()


async def run(host, home, directory, program, *args):
    image_dir = os.environ.pop("CLAUDEMACS_CODEX_IMAGES", None)
    # Keep SSH's stdio binary-clean. The TRAMP alias uses a different shell.
    ssh = ["ssh", "-T", "-o", "BatchMode=yes", "-o", "ConnectTimeout=10", host]
    codex = "CODEX_HOME=" + shlex.quote(home) + " codex.exe app-server"
    check = ("cd -- " + shlex.quote(directory) + " && " + codex
             + " daemon version >/dev/null && /usr/bin/cygpath -am .")
    check_proc = await asyncio.create_subprocess_exec(
        *ssh, check, stdin=asyncio.subprocess.DEVNULL, stdout=asyncio.subprocess.PIPE)
    stdout, _ = await check_proc.communicate()
    root = stdout.decode().rstrip("\r\n")
    if check_proc.returncode or root[1:3] != ":/" or "\n" in root:
        sys.exit(f"Check {host}:{directory} and start the Windows Codex daemon "
                 f"for {home} from a non-elevated terminal.")

    # A short private path avoids macOS's Unix socket path limit. Codex can
    # open multiple connections (e.g. feature check, session and reconnect).
    paths = SkillPaths()
    images = ImageFeed(image_dir, root) if image_dir else None
    with tempfile.TemporaryDirectory(prefix="claudemacs-", dir="/tmp") as tmp:
        path = os.path.join(tmp, "server.sock")

        async def handle(client):
            await relay(client, ssh + [codex + " proxy"], paths, images)

        async with unix_serve(handle, path, compression=None, max_size=None, close_timeout=1):
            client = await asyncio.create_subprocess_exec(
                program, "--remote", "unix://" + path, "--cd", root, *args)
            try:
                return await client.wait()
            finally:
                if client.returncode is None:
                    client.terminate()
                    await client.wait()


if __name__ == "__main__":
    if sys.argv[1:2] == ["--check"]:
        for program in ["ssh", *sys.argv[2:]]:
            if not shutil.which(program):
                sys.exit(f"Cannot find {program} on the local session PATH.")
        sys.exit(0)

    def stop_session(_signum, _frame):
        raise KeyboardInterrupt

    for sig in (signal.SIGHUP, signal.SIGTERM):
        signal.signal(sig, stop_session)
    try:
        sys.exit(asyncio.run(run(*sys.argv[1:])))
    except KeyboardInterrupt:
        sys.exit(130)
