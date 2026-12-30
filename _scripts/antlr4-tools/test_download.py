"""Offline checks for ANTLR tool JAR download and cache naming."""

import importlib.util
import io
import os
import sys
import tempfile
import types
import unittest
import zipfile
from pathlib import Path
from unittest.mock import patch
from urllib.error import HTTPError


sys.modules.setdefault("jdk", types.ModuleType("jdk"))
spec = importlib.util.spec_from_file_location(
    "antlr4_tool_runner", Path(__file__).with_name("antlr4_tool_runner.py")
)
runner = importlib.util.module_from_spec(spec)
spec.loader.exec_module(runner)


def jar_bytes():
    output = io.BytesIO()
    with zipfile.ZipFile(output, "w") as archive:
        archive.writestr("org/antlr/v4/Tool.class", b"test")
    return output.getvalue()


class DownloadTest(unittest.TestCase):
    def setUp(self):
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        runner.mvn_repo = self.directory.name
        self.jar = os.path.join(self.directory.name, "4.13.2", "antlr4-4.13.2-complete.jar")

    def test_maven_uses_canonical_name(self):
        for version in ("4.13.1", "4.13.2"):
            jar = os.path.join(self.directory.name, version, f"antlr4-{version}-complete.jar")
            with patch.object(runner, "urlopen", return_value=io.BytesIO(jar_bytes())) as download:
                self.assertEqual(runner.antlr4_jar(version), jar)
            self.assertIn(f"/antlr4-{version}-complete.jar", download.call_args.args[0])
            self.assertTrue(zipfile.is_zipfile(jar))

    def test_website_fallback_keeps_canonical_name(self):
        urls = []

        def download(url, timeout):
            urls.append(url)
            if "repo.maven.apache.org" in url:
                raise HTTPError(url, 503, "unavailable", {}, None)
            return io.BytesIO(jar_bytes())

        with patch.object(runner, "urlopen", side_effect=download):
            self.assertEqual(runner.antlr4_jar("4.13.2"), self.jar)
        self.assertIn("/antlr4-4.13.2-complete.jar", urls[0])
        self.assertIn("/antlr-4.13.2-complete.jar", urls[1])

    def test_invalid_cached_file_is_replaced(self):
        os.makedirs(os.path.dirname(self.jar))
        Path(self.jar).write_bytes(b"bad download")
        with patch.object(runner, "urlopen", return_value=io.BytesIO(jar_bytes())):
            self.assertEqual(runner.antlr4_jar("4.13.2"), self.jar)
        self.assertTrue(zipfile.is_zipfile(self.jar))


if __name__ == "__main__":
    unittest.main()
