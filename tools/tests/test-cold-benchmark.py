#!/usr/bin/env python3
"""Cold benchmark settings/home ownership checks in disposable repositories."""
import json
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[2]


class ColdBenchmarkTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix='sc4 cold wrapper ')
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.repo = self.root / 'repo with spaces'
        (self.repo / 'tools').mkdir(parents=True)
        shutil.copy2(REPO / 'tools/cold-start-benchmark', self.repo / 'tools/cold-start-benchmark')
        if (REPO / 'tools/lib/sbt-cli.sh').exists():
            (self.repo / 'tools/lib').mkdir()
            shutil.copy2(REPO / 'tools/lib/sbt-cli.sh', self.repo / 'tools/lib/sbt-cli.sh')
        (self.repo / 'config').mkdir()
        self.settings = self.repo / 'config/settings.properties'
        self.settings.write_bytes(b'private-source-settings=unchanged\n')
        self.tmp = self.root / 'temporary work'
        self.tmp.mkdir()
        self.capture = self.root / 'calls.jsonl'
        stub = self.repo / 'tools/sbt'
        stub.write_text('''#!/usr/bin/env python3
import json, os, pathlib, sys
with pathlib.Path(os.environ['CAPTURE']).open('a') as out:
    out.write(json.dumps({'argv': sys.argv[1:], 'home': os.environ.get('SC4_MENU_BUILDER_HOME'), 'cwd': os.getcwd()}) + '\\n')
sys.exit(int(os.environ.get('STUB_EXIT', '0')))
''')
        stub.chmod(0o755)
        self.env = dict(os.environ, TMPDIR=str(self.tmp), CAPTURE=str(self.capture))
        self.env.pop('SC4_MENU_BUILDER_SOURCE_HOME', None)
        self.env.pop('SC4_MENU_BUILDER_COLD_HOME', None)

    def run_wrapper(self, *arguments, **env):
        return subprocess.run([str(self.repo / 'tools/cold-start-benchmark'), *arguments],
                              env=dict(self.env, **env), cwd=self.root,
                              capture_output=True, text=True, timeout=10)

    def calls(self):
        return [json.loads(line) for line in self.capture.read_text().splitlines()]

    def test_existing_caller_settings_are_preserved_and_source_is_copied_to_fresh_child(self):
        parent = self.root / 'caller home'
        (parent / 'config').mkdir(parents=True)
        existing = parent / 'config/settings.properties'
        existing.write_bytes(b'caller-settings=keep\n')
        result = self.run_wrapper(SC4_MENU_BUILDER_COLD_HOME=str(parent))
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(existing.read_bytes(), b'caller-settings=keep\n')
        home = Path(self.calls()[0]['home'])
        self.assertEqual(home.parent.resolve(), parent.resolve())
        self.assertNotEqual(home, parent)
        self.assertEqual((home / 'config/settings.properties').read_bytes(), self.settings.read_bytes())

    def test_source_home_itself_can_be_parent_without_overwriting_source(self):
        before = self.settings.read_bytes()
        result = self.run_wrapper(SC4_MENU_BUILDER_COLD_HOME=str(self.repo))
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.settings.read_bytes(), before)
        self.assertNotEqual(Path(self.calls()[0]['home']), self.repo)

    def test_forwarded_options_remain_literal_and_jvm_home_is_explicit(self):
        query = 'Name "quoted" \\path; $HOME `literal`'
        result = self.run_wrapper(f'--draft-move-search={query}', '--iterations=2')
        self.assertEqual(result.returncode, 0, result.stderr)
        call = self.calls()[0]
        args = shlex.split(call['argv'][-1])[2:]
        self.assertIn(f'--draft-move-search={query}', args)
        self.assertIn('--iterations=2', args)
        self.assertIn('--force-plugin-scan', args)
        self.assertIn('--progress', args)
        self.assertIn(f"-J-Dsc4.menu.builder.home={call['home']}", call['argv'])
        self.assertEqual(Path(call['cwd']).resolve(), self.repo.resolve())

    def test_repeated_runs_retain_distinct_homes_including_failed_run(self):
        parent = self.root / 'retained parent'
        for exit_code in ('0', '7'):
            result = self.run_wrapper(SC4_MENU_BUILDER_COLD_HOME=str(parent), STUB_EXIT=exit_code)
            self.assertEqual(result.returncode, int(exit_code))
        homes = [Path(call['home']) for call in self.calls()]
        self.assertEqual(len(set(homes)), 2)
        self.assertTrue(all(home.is_dir() for home in homes))

    def test_line_break_arguments_fail_before_home_allocation(self):
        result = self.run_wrapper('--report-json=bad\npath')
        self.assertEqual(result.returncode, 2)
        self.assertFalse(self.capture.exists())
        self.assertEqual(list(self.tmp.iterdir()), [])

    def test_missing_settings_uses_defaults_in_new_retained_home(self):
        self.settings.unlink()
        result = self.run_wrapper()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn('using built-in default paths', result.stderr)
        home = Path(self.calls()[0]['home'])
        self.assertTrue(home.is_dir())
        self.assertFalse((home / 'config/settings.properties').exists())


if __name__ == '__main__':
    unittest.main()
