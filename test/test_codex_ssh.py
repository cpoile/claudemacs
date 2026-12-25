"""Protocol tests for the Windows skills adapter. Run with Python unittest."""

import json
from pathlib import Path
import runpy
import unittest

relay = runpy.run_path(str(Path(__file__).resolve().parents[1] / "claudemacs-codex-ssh.py"))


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


if __name__ == "__main__":
    unittest.main()
