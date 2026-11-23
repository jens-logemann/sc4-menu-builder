#!/usr/bin/env python3
"""Isolated wrapper contracts; pass a real pinned launcher as the sole argument."""

import hashlib
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[2]
LAUNCHER = Path(sys.argv.pop(1)).resolve() if len(sys.argv) > 1 else REPO / "tools/sbt-launch.jar"
WRAPPER = (REPO / "tools/sbt").read_text()
PIN = re.search(r'SBT_LAUNCH_SHA256="([0-9a-f]{64})"', WRAPPER).group(1)
if hashlib.sha256(LAUNCHER.read_bytes()).hexdigest() != PIN:
    raise SystemExit("Test input must be the real, checksum-verified pinned launcher")


class BootstrapTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="sc4 bootstrap tests ")
        self.root = Path(self.temp.name).resolve()
        (self.root / "tools").mkdir()
        (self.root / "project").mkdir()
        app = self.root / "src/main/resources/ch/jevans/sc4menu"
        app.mkdir(parents=True)
        shutil.copy2(REPO / "tools/sbt", self.root / "tools/sbt")
        shutil.copy2(REPO / "project/build.properties", self.root / "project/build.properties")
        shutil.copy2(REPO / "src/main/resources/ch/jevans/sc4menu/app.properties", app / "app.properties")
        self.bin = self.root / "bin"
        self.bin.mkdir()
        self.script("java", '''if [ "${1:-}" = "-version" ]; then
  echo 'openjdk version "'"${MOCK_JAVA_MAJOR:-25}"'.0.1"' >&2
else
  printf '%s\\n' "$@" > "$MOCK_JAVA_LOG"
fi
''')
        self.script("javac", "exit 0\n")
        self.script("curl", '''printf '%s\\n' "$@" > "$MOCK_CURL_LOG"
while [ "$#" -gt 0 ]; do
  if [ "$1" = "--output" ]; then shift; output="$1"; fi
  shift
done
case "${MOCK_DOWNLOAD:-ok}" in
  fail) printf partial > "$output"; exit 22 ;;
  corrupt) printf corrupt > "$output" ;;
  *) cp "$MOCK_LAUNCHER" "$output" ;;
esac
''')
        self.env = dict(os.environ, PATH=str(self.bin) + os.pathsep + os.environ["PATH"],
                        MOCK_LAUNCHER=str(LAUNCHER), MOCK_JAVA_LOG=str(self.root / "java.log"),
                        MOCK_CURL_LOG=str(self.root / "curl.log"))
        cleanup = self.root / "tools/unrequested-helper"
        cleanup.write_text("#!/bin/bash\necho unrequested-helper-invoked >&2\nexit 99\n")
        cleanup.chmod(0o755)
        self.jar = self.root / "tools/sbt-launch.jar"

    def tearDown(self):
        self.temp.cleanup()

    def script(self, name, content):
        path = self.bin / name
        path.write_text("#!/bin/bash\nset -eu\n" + content)
        path.chmod(0o755)

    def run_wrapper(self, *args):
        result = subprocess.run(["/bin/bash", str(self.root / "tools/sbt"), *args],
                                env=self.env, cwd=self.root.parent, capture_output=True, text=True, timeout=15)
        self.assertEqual(list((self.root / "tools").glob(".sbt-launch.*")), [])
        return result

    def assert_not_launched(self, result, message):
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(message, result.stderr)
        self.assertFalse((self.root / "java.log").exists())

    def test_download_verify_and_forward_arguments_in_space_path(self):
        result = self.run_wrapper("-J-Xmx2G", "set Test / parallelExecution := false", "test")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(hashlib.sha256(self.jar.read_bytes()).hexdigest(), PIN)
        curl_args = (self.root / "curl.log").read_text().splitlines()
        self.assertIn("--fail", curl_args)
        self.assertIn("=https", curl_args)
        self.assertIn("--max-time", curl_args)
        self.assertEqual(curl_args[-1], "https://repo.maven.apache.org/maven2/org/scala-sbt/sbt-launch/1.12.11/sbt-launch-1.12.11.jar")
        java_args = (self.root / "java.log").read_text().splitlines()
        self.assertIn("-Xmx2G", java_args)
        self.assertEqual(java_args[-4:], ["-jar", str(self.jar), "set Test / parallelExecution := false", "test"])

    def test_cached_launcher_needs_no_download(self):
        shutil.copy2(LAUNCHER, self.jar)
        self.env["MOCK_DOWNLOAD"] = "fail"
        result = self.run_wrapper("test")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse((self.root / "curl.log").exists())

    def test_bootstrap_does_not_invoke_unrequested_helper(self):
        shutil.copy2(LAUNCHER, self.jar)
        result = self.run_wrapper("compile")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertNotIn("unrequested-helper-invoked", result.stderr)
        self.assertEqual((self.root / "java.log").read_text().splitlines()[-1], "compile")

    def test_source_launcher_dispatches_current_sources_without_unrequested_helper(self):
        shutil.copy2(LAUNCHER, self.jar)
        shutil.copy2(REPO / "start.sh", self.root / "start.sh")
        result = subprocess.run(["/bin/bash", str(self.root / "start.sh")],
                                env=self.env, cwd=self.root.parent, capture_output=True, text=True, timeout=15)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertNotIn("unrequested-helper-invoked", result.stderr)
        arguments = (self.root / "java.log").read_text().splitlines()
        self.assertEqual(arguments[-1], "Compile / runMain ch.jevans.sc4menu.ui.MainApp")
        self.assertIn("-Dsbt.supershell=false", arguments)

    def test_symlink_checkout_uses_physical_launcher_path(self):
        shutil.copy2(LAUNCHER, self.jar)
        alias = self.root / 'checkout-alias'
        alias.symlink_to(self.root, target_is_directory=True)
        result = subprocess.run([str(alias / 'tools/sbt'), 'test'], env=self.env,
                                capture_output=True, text=True, timeout=15)
        self.assertEqual(result.returncode, 0, result.stderr)
        arguments = (self.root / 'java.log').read_text().splitlines()
        self.assertIn(str(self.jar.resolve()), arguments)
        self.assertNotIn(str(alias / 'tools/sbt-launch.jar'), arguments)

    def test_corrupt_cache_is_preserved_and_not_executed(self):
        self.jar.write_bytes(b"corrupt")
        self.assert_not_launched(self.run_wrapper("test"), "checksum mismatch")
        self.assertEqual(self.jar.read_bytes(), b"corrupt")
        self.assertFalse((self.root / "curl.log").exists())

    def test_corrupt_download_is_not_installed(self):
        self.env["MOCK_DOWNLOAD"] = "corrupt"
        self.assert_not_launched(self.run_wrapper("test"), "checksum mismatch")
        self.assertFalse(self.jar.exists())

    def test_partial_download_failure_is_cleaned(self):
        self.env["MOCK_DOWNLOAD"] = "fail"
        self.assert_not_launched(self.run_wrapper("test"), "download failed")
        self.assertFalse(self.jar.exists())

    def test_invalid_jvm_argument_fails_before_network(self):
        self.assert_not_launched(self.run_wrapper("-J"), "Invalid sbt JVM argument")
        self.assertFalse((self.root / "curl.log").exists())

    def test_old_java_fails_before_network(self):
        self.env["MOCK_JAVA_MAJOR"] = "21"
        self.assert_not_launched(self.run_wrapper("test"), "requires JDK 25")
        self.assertFalse((self.root / "curl.log").exists())

    def test_java_stub_failure_has_actionable_message(self):
        self.script("java", "exit 1\n")
        self.assert_not_launched(self.run_wrapper("test"), "Could not run Java. Install JDK 25")
        self.assertFalse((self.root / "curl.log").exists())

    def test_version_drift_fails_before_network(self):
        (self.root / "project/build.properties").write_text("sbt.version=1.12.10\n")
        self.assert_not_launched(self.run_wrapper("test"), "version pins disagree")
        self.assertFalse((self.root / "curl.log").exists())


if __name__ == "__main__":
    unittest.main()
