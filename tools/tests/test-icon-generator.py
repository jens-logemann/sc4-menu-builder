#!/usr/bin/env python3
"""Execute icon wrapper ownership contracts entirely in disposable directories."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import time
import unittest

REPO = Path(__file__).resolve().parents[2]


class IconGeneratorTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="sc4 icon wrapper ")
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.tools = self.root / "tools"
        source = self.tools / "icon-generator"
        source.mkdir(parents=True)
        (source / "AppIconGenerator.java").write_text("fixture")
        shutil.copy2(REPO / "tools/generate-app-icons", self.tools)
        self.tmp = self.root / "temporary work"
        self.tmp.mkdir()
        self.bin = self.root / "bin"
        self.bin.mkdir()
        self.script("javac", '''printf '%s\\n' "$2" >> "$CAPTURE"
if [[ ${HOLD:-0} == 1 ]]; then
  until [[ -f "$RELEASE" ]]; do sleep 0.02; done
fi
exit "${COMPILE_EXIT:-0}"
''')
        self.script("java", 'exit "${RUN_EXIT:-0}"\n')
        self.capture = self.root / "captured paths"
        self.release = self.root / "release"
        self.env = dict(os.environ, PATH=f"{self.bin}:{os.environ['PATH']}",
                        TMPDIR=str(self.tmp), CAPTURE=str(self.capture), RELEASE=str(self.release))

    def script(self, name, body):
        path = self.bin / name
        path.write_text("#!/usr/bin/env bash\nset -eu\n" + body)
        path.chmod(0o755)

    def run_wrapper(self, **env):
        return subprocess.run([str(self.tools / "generate-app-icons")],
                              env=dict(self.env, **env), capture_output=True, text=True, timeout=10)

    def test_existing_fixed_directory_is_preserved_and_owned_workspace_cleaned(self):
        legacy = self.tmp / "sc4-menu-builder-icon-generator"
        legacy.mkdir()
        sentinel = legacy / "unrelated"
        sentinel.write_text("keep")
        result = self.run_wrapper()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(sentinel.read_text(), "keep")
        workspace = Path(self.capture.read_text().strip())
        self.assertNotEqual(workspace, legacy)
        self.assertFalse(workspace.exists())

    def test_existing_fixed_symlink_and_target_are_preserved(self):
        target = self.root / "unrelated target"
        target.mkdir()
        (target / "sentinel").write_text("keep")
        legacy = self.tmp / "sc4-menu-builder-icon-generator"
        legacy.symlink_to(target, target_is_directory=True)
        self.assertEqual(self.run_wrapper().returncode, 0)
        self.assertTrue(legacy.is_symlink())
        self.assertEqual((target / "sentinel").read_text(), "keep")

    def test_failed_compilation_and_execution_clean_only_owned_workspace(self):
        for stage in ("COMPILE_EXIT", "RUN_EXIT"):
            with self.subTest(stage=stage):
                result = self.run_wrapper(**{stage: "7"})
                self.assertEqual(result.returncode, 7)
                self.assertTrue(all(not Path(p).exists() for p in self.capture.read_text().splitlines()))

    def test_concurrent_invocations_use_distinct_workspaces(self):
        processes = [subprocess.Popen([str(self.tools / "generate-app-icons")],
                                     env=dict(self.env, HOLD="1"), stdout=subprocess.PIPE,
                                     stderr=subprocess.PIPE, text=True) for _ in range(2)]
        try:
            deadline = time.monotonic() + 5
            paths = []
            while time.monotonic() < deadline:
                paths = self.capture.read_text().splitlines() if self.capture.exists() else []
                if len(paths) == 2:
                    break
                time.sleep(0.02)
            self.assertEqual(len(paths), 2)
            self.assertEqual(len(set(paths)), 2)
            self.assertTrue(all(Path(p).is_dir() for p in paths))
        finally:
            self.release.touch()
            for process in processes:
                _, stderr = process.communicate(timeout=10)
                self.assertEqual(process.returncode, 0, stderr)
        self.assertTrue(all(not Path(p).exists() for p in paths))


if __name__ == "__main__":
    unittest.main()
