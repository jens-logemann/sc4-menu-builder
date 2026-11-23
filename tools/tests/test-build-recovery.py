#!/usr/bin/env python3
"""Execution contracts for recovery wrappers; never touch the primary build cache."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[2]


class RecoveryTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix='sc4 recovery [literal]. ')
        self.addCleanup(self.temp.cleanup)
        self.base = Path(self.temp.name).resolve()
        self.repo = self.base / 'repo'
        (self.repo / 'tools/lib').mkdir(parents=True)
        for name in ('rebuild', 'purge-build-quarantine', 'lib/build-recovery.sh'):
            shutil.copy2(REPO / 'tools' / name, self.repo / 'tools' / name)
        self.bin = self.base / 'bin'
        self.bin.mkdir()
        self.env = dict(os.environ, PATH=f'{self.bin}:{os.environ["PATH"]}', PGREP_STATUS='1')
        self.script('pgrep', '#!/bin/bash\nprintf "%s" "$2" > "$PROBE"\nexit "$PGREP_STATUS"\n')
        self.env['PROBE'] = str(self.base / 'pattern')
        self.script('sbt', '#!/bin/bash\nprintf "%s\\n" "$PWD" "$@" > "$RECORD"\n', self.repo / 'tools')
        self.env['RECORD'] = str(self.base / 'record')

    def script(self, name, text, parent=None):
        path = (parent or self.bin) / name
        path.write_text(text)
        path.chmod(0o755)

    def run_tool(self, name, *args):
        return subprocess.run([str(self.repo / 'tools' / name), *args], cwd=self.base,
                              env=self.env, text=True, capture_output=True)

    def stale(self):
        for name in ('task-temp-directory', 'bg-jobs'):
            path = self.repo / 'target' / name
            path.mkdir(parents=True)
            (path / 'sentinel').write_text(name)

    def test_quarantine_compile_and_owned_purge(self):
        self.stale()
        result = self.run_tool('rebuild')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.base / 'record').read_text().splitlines(), [str(self.repo), 'clean', 'compile'])
        root = self.repo / '.build-cache/quarantine'
        owned = list(root.iterdir())
        self.assertEqual(len(owned), 1)
        for name in ('task-temp-directory', 'bg-jobs'):
            self.assertEqual((owned[0] / name / 'sentinel').read_text(), name)
        unrelated = root / 'rebuild-20260101-000000'
        unrelated.mkdir()
        (unrelated / 'sentinel').write_text('keep')
        external = self.base / 'external'
        external.mkdir()
        (external / 'sentinel').write_text('keep')
        (root / 'rebuild-link').symlink_to(external, target_is_directory=True)
        result = self.run_tool('purge-build-quarantine')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(owned[0].exists())
        self.assertEqual((unrelated / 'sentinel').read_text(), 'keep')
        self.assertEqual((external / 'sentinel').read_text(), 'keep')

    def test_repeated_rebuilds_have_unique_children(self):
        self.stale()
        self.assertEqual(self.run_tool('rebuild').returncode, 0)
        self.stale()
        self.assertEqual(self.run_tool('rebuild').returncode, 0)
        self.assertEqual(len(list((self.repo / '.build-cache/quarantine').iterdir())), 2)

    def test_symlink_ancestors_and_sources_refuse_without_mutation(self):
        for name in ('target', 'target/bg-jobs', '.build-cache', '.build-cache/quarantine'):
            for tool in ('rebuild', 'purge-build-quarantine'):
                if tool.startswith('purge') and name == 'target/bg-jobs':
                    continue
                with self.subTest(name=name, tool=tool):
                    path = self.repo / name
                    if path.exists():
                        shutil.rmtree(path)
                    path.parent.mkdir(parents=True, exist_ok=True)
                    external = self.base / 'external'
                    external.mkdir(exist_ok=True)
                    (external / 'sentinel').write_text('keep')
                    path.symlink_to(external, target_is_directory=True)
                    result = self.run_tool(tool)
                    self.assertNotEqual(result.returncode, 0)
                    self.assertEqual((external / 'sentinel').read_text(), 'keep')
                    self.assertFalse((self.base / 'record').exists())
                    path.unlink()

    def test_process_busy_and_errors_refuse(self):
        self.stale()
        for status in ('0', '2', '127'):
            with self.subTest(status=status):
                self.env['PGREP_STATUS'] = status
                for tool in ('rebuild', 'purge-build-quarantine'):
                    self.assertNotEqual(self.run_tool(tool).returncode, 0)
                self.assertTrue((self.repo / 'target/bg-jobs/sentinel').exists())
        pattern = (self.base / 'pattern').read_text()
        self.assertIn(r'\[literal\]', pattern)
        self.assertIn(r'sbt-launch\.jar', pattern)

    def test_find_failure_deletes_nothing(self):
        self.stale()
        self.assertEqual(self.run_tool('rebuild').returncode, 0)
        root = self.repo / '.build-cache/quarantine'
        owned = next(root.iterdir())
        self.env['CANDIDATE'] = str(owned)
        self.script('find', '#!/bin/bash\nprintf "%s\\0" "$CANDIDATE"\nexit 1\n')
        result = self.run_tool('purge-build-quarantine')
        self.assertNotEqual(result.returncode, 0)
        self.assertTrue((owned / 'bg-jobs/sentinel').exists())
        self.assertFalse((self.repo / '.build-cache/recovery.lock').exists())

    def test_lock_spans_foreground_build_and_failure(self):
        self.script('sbt', '#!/bin/bash\necho ready\nread -r release\nexit 3\n', self.repo / 'tools')
        process = subprocess.Popen([str(self.repo / 'tools/rebuild')], cwd=self.base,
                                   env=self.env, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                   stderr=subprocess.PIPE, text=True)
        try:
            self.assertEqual(process.stdout.readline().strip(), 'ready')
            for tool in ('rebuild', 'purge-build-quarantine'):
                self.assertNotEqual(self.run_tool(tool).returncode, 0)
            process.communicate('release\n', timeout=10)
            self.assertEqual(process.returncode, 3)
            self.assertFalse((self.repo / '.build-cache/recovery.lock').exists())
        finally:
            if process.poll() is None:
                process.kill()
                process.communicate()

    def test_age_policy_and_recovery_lock(self):
        self.stale()
        self.assertEqual(self.run_tool('rebuild').returncode, 0)
        root = self.repo / '.build-cache/quarantine'
        owned = next(root.iterdir())
        self.assertEqual(self.run_tool('purge-build-quarantine', '--older-than-days', '1').returncode, 0)
        self.assertTrue(owned.exists())
        os.utime(owned, (1, 1))
        self.assertEqual(self.run_tool('purge-build-quarantine', '--older-than-days', '1').returncode, 0)
        self.assertFalse(owned.exists())
        lock = self.repo / '.build-cache/recovery.lock'
        lock.mkdir()
        for tool in ('rebuild', 'purge-build-quarantine'):
            self.assertNotEqual(self.run_tool(tool).returncode, 0)
        self.assertTrue(lock.exists())


if __name__ == '__main__':
    unittest.main()
