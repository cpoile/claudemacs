"""Protocol tests for the Windows skills adapter. Run with Python unittest."""

import json
import os
from pathlib import Path
import runpy
import subprocess
import sys
import tempfile
import unittest

helper = Path(__file__).resolve().parents[1] / "claudemacs-codex-ssh.py"
relay = runpy.run_path(str(helper))


class PreflightTests(unittest.TestCase):
    def test_check_uses_session_path_without_launching_programs(self):
        with tempfile.TemporaryDirectory() as directory:
            def check():
                return subprocess.run([sys.executable, helper, "--check", "codex"],
                                      env=dict(os.environ, PATH=directory),
                                      capture_output=True, text=True, timeout=5)

            for name in ("ssh", "codex"):
                result = check()
                self.assertNotEqual(0, result.returncode)
                self.assertIn(f"Cannot find {name}", result.stderr)
                stub = Path(directory) / name
                stub.write_text("#!/bin/sh\nexit 1\n")
                stub.chmod(0o700)
            result = check()
            self.assertEqual(0, result.returncode, result.stderr)

    def test_missing_dependency(self):
        result = subprocess.run([sys.executable, "-I", "-S", helper, "--check"],
                                capture_output=True, text=True, timeout=5)
        self.assertNotEqual(0, result.returncode)
        self.assertIn("websockets>=15", result.stderr)
        self.assertNotIn("Traceback", result.stderr)


class Messages:
    def __init__(self):
        self.sent = []

    async def send(self, data):
        self.sent.append(data)

    async def __aiter__(self):
        for data in self.sent:
            yield data


class SkillTests(unittest.IsolatedAsyncioTestCase):
    async def test_response_and_selection(self):
        paths, pending = relay["SkillPaths"](), set()
        original = r"C:\Users\Me\My Skill\SKILL.md"
        source, output = Messages(), Messages()
        await source.send('{"id":7, "method":"skills/list"}')
        await relay["forward"](source, output, paths, pending, True)
        self.assertEqual(source.sent, output.sent)
        source, output = Messages(), Messages()
        await source.send('{"id":7, "method":"approval", "params":{}}')
        await source.send('{"id":8, "result":{"data":[]}}')
        await source.send(json.dumps({"id": 7, "result": {"data": [{
            "cwd": "C:/work", "errors": [], "skills": [
                {"path": original, "interface": {"iconSmall": r"C:\icons\a.png"}},
                {"path": "/already/absolute", "interface": None}]}]}}))
        await relay["forward"](source, output, paths, pending, False)
        self.assertFalse(pending)
        self.assertEqual(source.sent[:2], output.sent[:2])
        group = json.loads(output.sent[-1])["result"]["data"][0]
        self.assertEqual(group["cwd"], "C:/work")
        first, second = group["skills"]
        self.assertTrue(first["path"].startswith("/"))
        self.assertTrue(first["interface"]["iconSmall"].startswith("/"))
        self.assertEqual(second["path"], "/already/absolute")
        for method in ("turn/start", "turn/steer"):
            items = [{"type": "skill", "path": first["path"]},
                     {"type": "text", "text": first["path"]}]
            request = {"method": method, "params": {"input": items}}
            self.assertTrue(paths.restore(request))
            self.assertEqual(items[0]["path"], original)
            self.assertEqual(items[1]["text"], first["path"])
        request = {"method": "skills/config/write", "params": {"path": first["path"]}}
        self.assertTrue(paths.restore(request))
        self.assertEqual(request["params"]["path"], original)

    def test_unmapped_paths_are_untouched(self):
        paths = relay["SkillPaths"]()
        for path in ("C:/missing", "/local/skill", None):
            self.assertFalse(paths.restore({"method": "skills/config/write",
                                            "params": {"path": path}}))


class ImageTests(unittest.IsolatedAsyncioTestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.file = Path(self.tmp.name) / 'images.json'
        self.feed = relay['ImageFeed'](self.tmp.name, 'C:/work')
        self.requests = {}

    def snapshot(self):
        return json.loads(self.file.read_text())

    async def message(self, message, upstream=False):
        source, dest = Messages(), Messages()
        await source.send(json.dumps(message, ensure_ascii=False))
        await relay['forward'](source, dest, relay['SkillPaths'](), set(),
                               upstream, self.feed, self.requests)
        self.assertEqual(source.sent, dest.sent)

    async def resume(self, thread, items):
        await self.message({'id': 3, 'method': 'thread/resume',
                            'params': {'threadId': thread}}, True)
        await self.message({'id': 3, 'result': {'thread': {
            'id': thread, 'turns': [{'items': items}]}}})

    async def completed(self, item, thread='a'):
        await self.message({'method': 'item/completed',
                            'params': {'threadId': thread, 'item': item}})

    async def test_live_and_resume(self):
        await self.resume('a', [{'type': 'imageView', 'path': r'C:\work\test.PNG'}])
        first = self.snapshot()
        self.assertEqual(first['paths'], ['test.PNG'])
        await self.completed({'type': 'imageView', 'path': 'hidden.png'}, 'other')
        await self.completed({'type': 'agentMessage', 'text': 'only text'})
        self.assertEqual(first, self.snapshot())
        await self.completed({'type': 'agentMessage', 'text':
                              '![jpg](other.jpg) then ![a](s.png) ![b](build/pic%201.png)'})
        self.assertEqual(self.snapshot()['paths'], ['build/pic 1.png', 's.png', 'test.PNG'])
        await self.completed({'type': 'imageGeneration', 'savedPath': 'C:/work/s.png'})
        self.assertEqual(self.snapshot()['paths'], ['s.png', 'build/pic 1.png', 'test.PNG'])
        await self.resume('b', [])
        self.assertEqual(self.snapshot()['paths'], [])

    async def test_paths(self):
        await self.resume('a', [])
        for bad in ('../a.png', '/etc/other.png', 'C:/worker/a.png', 'D:/work/a.png',
                    'x:secret.png', '//host/share/a.png', 'https://example.org/a.png',
                    'not.png.exe', 'foo\nb.png', 'bad\tname.png'):
            await self.completed({'type': 'imageView', 'path': bad})
        self.assertEqual(self.snapshot()['paths'], [])
        await self.completed({'type': 'agentMessage', 'text':
                              '![a](<a b.png>) ![b](file:///C:/work/a(2).png "v")'})
        self.assertEqual(self.snapshot()['paths'], ['a(2).png', 'a b.png'])

    async def test_paginated_and_late_results(self):
        await self.resume('a', [])
        first = self.snapshot()
        for i in (1, 2, 3):
            await self.message({'id': i, 'method': 'thread/items/list',
                                'params': {'threadId': 'a', 'sortDirection': 'desc'}}, True)
        def history(i, names):
            return {'id': i, 'result': {'data': [
                {'item': {'type': 'imageView', 'path': name}} for name in names]}}
        await self.message(history(1, ['new.png', 'old.png']))
        self.assertGreater(self.snapshot()['revision'], first['revision'])
        await self.completed({'type': 'imageView', 'path': 'live.png'})
        revision = self.snapshot()['revision']
        await self.message(history(2, ['older.png']))
        self.assertEqual(self.snapshot(), {'paths': ['live.png', 'new.png', 'old.png',
                                                     'older.png'], 'revision': revision})
        await self.resume('b', [])
        await self.message(history(3, ['ignored.png']))
        self.assertEqual(self.snapshot()['paths'], [])

    async def test_failed_preview_does_not_disrupt_session(self):
        await self.resume('a', [])
        self.tmp.cleanup()
        await self.completed({'type': 'imageView', 'path': 'abc.png'})
        await self.completed({'type': 'agentMessage', 'text': None})

    async def test_turns_page_bounded_and_scoped(self):
        await self.message({'method': 'thread/start', 'id': 5}, True)
        await self.message({'id': 5, 'result': {'thread': {'id': 'a'}}})
        await self.message({'method': 'thread/turns/list', 'id': 6,
                            'params': {'threadId': 'a', 'sortDirection': 'desc'}}, True)
        rows = [{'items': [{'type': 'imageView', 'path': f'{n}.png'}]} for n in range(90)]
        await self.message({'id': 6, 'result': {'data': rows}})
        self.assertEqual(self.snapshot()['paths'], [f'{n}.png' for n in range(64)])
        await self.completed({'type': 'agentMessage', 'text': '![new](new.png)'})
        self.assertEqual(self.snapshot()['paths'][0], 'new.png')
        self.assertEqual(len(self.snapshot()['paths']), 64)


if __name__ == "__main__":
    unittest.main()
