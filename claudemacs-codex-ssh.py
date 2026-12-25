"""Connect a local Codex TUI to a Windows daemon through MSYS2 and SSH."""

import asyncio
import json
import os
from pathlib import PureWindowsPath
import shlex
import signal
import socket
import sys
import tempfile

from websockets.asyncio.client import connect
from websockets.asyncio.server import unix_serve
from websockets.exceptions import ConnectionClosed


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


async def forward(source, destination, paths, pending, upstream):
    async for raw in source:
        # Preserve every other message verbatim, including tool output.
        if isinstance(raw, str) and (upstream or pending):
            msg = json.loads(raw)
            if isinstance(msg, dict):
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


async def relay(client, command, paths):
    # A socket pair carries the official proxy's WebSocket bytes over stdio.
    # No TCP ports are opened on either machine.
    local, child = socket.socketpair()
    with child:
        ssh = await asyncio.create_subprocess_exec(*command, stdin=child, stdout=child)
    try:
        async with connect("ws://localhost/", sock=local, proxy=None,
                           compression=None, max_size=None, close_timeout=1) as server:
            pending = set()
            tasks = [asyncio.create_task(forward(client, server, paths, pending, True)),
                     asyncio.create_task(forward(server, client, paths, pending, False))]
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
    with tempfile.TemporaryDirectory(prefix="claudemacs-", dir="/tmp") as tmp:
        path = os.path.join(tmp, "server.sock")

        async def handle(client):
            await relay(client, ssh + [codex + " proxy"], paths)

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
    def stop_session(_signum, _frame):
        raise KeyboardInterrupt

    for sig in (signal.SIGHUP, signal.SIGTERM):
        signal.signal(sig, stop_session)
    try:
        sys.exit(asyncio.run(run(*sys.argv[1:])))
    except KeyboardInterrupt:
        sys.exit(130)
