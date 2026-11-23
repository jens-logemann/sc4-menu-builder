#!/usr/bin/env python3
"""Disposable wrapper ownership/argument contracts; real sbt parsing is checked separately."""
import json
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[2]


class PerfCheckTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="sc4 perf wrapper ")
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.repo = self.root / "repository with spaces"
        (self.repo / "tools").mkdir(parents=True)
        shutil.copy2(REPO / "tools/perf-check", self.repo / "tools/perf-check")
        (self.repo / "tools/lib").mkdir()
        shutil.copy2(REPO / "tools/lib/sbt-cli.sh", self.repo / "tools/lib/sbt-cli.sh")
        self.capture = self.root / "calls.jsonl"
        stub = self.repo / "tools/sbt"
        stub.write_text('''#!/usr/bin/env python3
import json, os, pathlib, sys
capture = pathlib.Path(os.environ['CAPTURE'])
calls = capture.read_text().splitlines() if capture.exists() else []
with capture.open('a') as out:
    out.write(json.dumps({'argv': sys.argv[1:], 'home': os.environ.get('SC4_MENU_BUILDER_HOME')}) + '\\n')
sys.exit(7 if os.environ.get('FAIL_CALL') == str(len(calls) + 1) else 0)
''')
        stub.chmod(0o755)
        self.tmp = self.root / "temp with spaces"
        self.tmp.mkdir()
        self.env = dict(os.environ, CAPTURE=str(self.capture), TMPDIR=str(self.tmp))

    def run_wrapper(self, *args, cwd=None, **env):
        return subprocess.run([str(self.repo / "tools/perf-check"), *args],
                              cwd=cwd or self.repo, env=dict(self.env, **env),
                              capture_output=True, text=True, timeout=10)

    def calls(self):
        return [json.loads(line) for line in self.capture.read_text().splitlines()]

    def arguments(self, call):
        return shlex.split(call['argv'][-1])[2:]

    def workspace(self, call):
        fixture_arg = next(arg for arg in self.arguments(call) if arg.startswith('--root='))
        return Path(fixture_arg.removeprefix('--root=')).parent

    def test_caller_parent_and_existing_data_survive_success_and_failure(self):
        parent = self.root / "caller parent"
        parent.mkdir()
        sentinel = parent / "private sentinel"
        sentinel.write_text("keep")
        for failure in ('0', '1', '2', '3'):
            with self.subTest(failure=failure):
                self.capture.unlink(missing_ok=True)
                result = self.run_wrapper(f'--root={parent}', FAIL_CALL=failure)
                self.assertEqual(result.returncode, 0 if failure == '0' else 7, result.stderr)
                self.assertEqual(sentinel.read_text(), "keep")
                workspace = self.workspace(self.calls()[0])
                self.assertNotEqual(workspace, parent)
                self.assertEqual(workspace.parent.resolve(), parent.resolve())
                self.assertFalse(workspace.exists())

    def test_keep_retains_only_run_child_and_home_is_isolated_for_every_phase(self):
        parent = self.root / "caller parent"
        result = self.run_wrapper(f'--root={parent}', '--keep')
        self.assertEqual(result.returncode, 0, result.stderr)
        calls = self.calls()
        self.assertEqual(len(calls), 3)
        workspace = self.workspace(calls[0])
        self.assertTrue(workspace.is_dir())
        self.assertEqual({call['home'] for call in calls}, {str(workspace / 'app-home')})
        for call in calls:
            self.assertIn(f"-J-Dsc4.menu.builder.home={workspace / 'app-home'}", call['argv'])
        self.assertIn(str(workspace / 'reports'), result.stdout)

    def test_arguments_preserve_spaces_quotes_backslashes_and_shell_metacharacters(self):
        search = 'Name "quoted" \\path; $HOME `literal`'
        result = self.run_wrapper('--keep', f'--draft-move-search={search}')
        self.assertEqual(result.returncode, 0, result.stderr)
        calls = self.calls()
        for call in calls[1:]:
            args = self.arguments(call)
            self.assertIn(f'--draft-move-search={search}', args)
            self.assertIn(f"--plugins={self.workspace(calls[0]) / 'fixture/Plugins'}", args)
            self.assertTrue(any(arg.startswith('--require-detail=pluginsScanSource=') for arg in args))
            self.assertFalse(any(arg in ('quoted', '$HOME') for arg in args))

    def test_default_owned_workspace_is_cleaned(self):
        result = self.run_wrapper()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.workspace(self.calls()[0]).exists())
        self.assertEqual(list(self.tmp.iterdir()), [])

    def test_invocation_outside_repository_resolves_its_own_tools(self):
        result = self.run_wrapper('--keep', cwd=self.root)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(len(self.calls()), 3)

    def test_relative_tmpdir_is_resolved_before_repository_directory_change(self):
        result = self.run_wrapper(cwd=self.root, TMPDIR=self.tmp.name)
        self.assertEqual(result.returncode, 0, result.stderr)
        workspace = self.workspace(self.calls()[0])
        self.assertTrue(workspace.is_absolute())
        self.assertEqual(workspace.parent.resolve(), self.tmp.resolve())
        self.assertFalse(workspace.exists())

    def test_scenario_normalization_retains_matching_guards(self):
        result = self.run_wrapper('--scenarios=TREE, Selected-Menu')
        self.assertEqual(result.returncode, 0, result.stderr)
        calls = self.calls()
        for call in calls[1:]:
            self.assertIn('--scenario=tree,selected-menu', self.arguments(call))
            self.assertTrue(any(arg.startswith('--max-span-ms=selected*target*analysis:')
                                for arg in self.arguments(call)))
        self.assertIn('--forbid-span-detail=selected*target*analysis:displayFullImageReads',
                      self.arguments(calls[2]))

    def test_concurrent_runs_under_caller_parent_use_distinct_children(self):
        parent = self.root / 'shared caller parent'
        parent.mkdir()
        processes = [subprocess.Popen([str(self.repo / 'tools/perf-check'), f'--root={parent}'],
                                      env=self.env, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                      text=True) for _ in range(2)]
        try:
            for process in processes:
                _, stderr = process.communicate(timeout=10)
                self.assertEqual(process.returncode, 0, stderr)
            fixtures = [call for call in self.calls() if 'SyntheticPerformanceFixtureCli' in call['argv'][-1]]
            workspaces = [self.workspace(call) for call in fixtures]
            self.assertEqual(len(set(workspaces)), 2)
            self.assertTrue(all(not workspace.exists() for workspace in workspaces))
            self.assertTrue(parent.is_dir())
        finally:
            for process in processes:
                if process.poll() is None:
                    process.kill()
                    process.communicate()

    def test_messy_partial_source_guards_and_clean_complete_source_guards(self):
        for mode in ('--messy', '--clean'):
            with self.subTest(mode=mode):
                self.capture.unlink(missing_ok=True)
                result = self.run_wrapper('--profile=synthetic-expanded', mode)
                self.assertEqual(result.returncode, 0, result.stderr)
                cold, warm = [self.arguments(call) for call in self.calls()[1:]]
                if mode == '--messy':
                    self.assertIn('--require-event=restored*all*entries*row-search*incomplete*source', cold)
                    self.assertIn('--require-event-detail=tree*entry*summary*cache*persistence:saveSkipped=true', warm)
                    self.assertIn('--require-span-detail=snapshot*startup*menu*graph*cache*save:status=skipped-incomplete', warm)
                    self.assertNotIn('--require-span=plugin*graph*cache*hit', warm)
                else:
                    self.assertIn('--require-span=plugin*graph*cache*hit', warm)
                    self.assertIn('--require-event-detail=restored*all*entries*startup*guard:rowSearchIndex=Hit', warm)
                    self.assertTrue(any(arg.startswith('--max-span-ms=restored*all*entries*candidate*') for arg in cold))
                self.assertIn('--forbid-span-detail=selected*target*analysis:displayFullImageReads', warm)

    def test_invalid_scenarios_and_line_breaks_fail_before_allocation(self):
        for argument in ('--root=', '--scenarios=unknown', '--scenarios= , ', '--draft-move-search=a\nb'):
            with self.subTest(argument=argument):
                result = self.run_wrapper(argument)
                self.assertEqual(result.returncode, 2)
                self.assertFalse(self.capture.exists())
                self.assertEqual(list(self.tmp.iterdir()), [])

    def test_invalid_numeric_options_fail_before_work_or_allocation(self):
        for argument in ('--menus=0', '--packages=-1', '--entries-per-package=abc',
                         '--packages=999999999999999999999', '--cold-max-wall-ms=0'):
            with self.subTest(argument=argument):
                result = self.run_wrapper(argument)
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertFalse(self.capture.exists())
                self.assertEqual(list(self.tmp.iterdir()), [])


if __name__ == '__main__':
    unittest.main()
