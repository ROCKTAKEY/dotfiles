import importlib.util
from pathlib import Path
import subprocess
import unittest

spec = importlib.util.spec_from_file_location('project_launch', Path(__file__).with_name('codex-project-launch-test.py'))
fixture = importlib.util.module_from_spec(spec)
spec.loader.exec_module(fixture)
LAUNCHERS = fixture.LAUNCHERS


class ExecFilesTest(unittest.TestCase):
    def setUp(self):
        fixture.ProjectLaunchTest.setUp(self)
        self.schema = self.base / 'schema with spaces.json'
        self.schema.write_text('{}')
        self.output = self.base / 'output with spaces.json'

    def run_exec(self, name, args):
        return subprocess.run([str(fixture.LOCAL / 'bin' / name), *args],
                              cwd=self.project, env=self.env, text=True, capture_output=True)

    def test_only_named_files_are_mounted_and_arguments_are_preserved(self):
        for name in LAUNCHERS:
            for equals in (False, True):
                with self.subTest(name=name, equals=equals):
                    self.output.write_text('keep existing contents')
                    flags = [('--output-schema', self.schema), ('--output-last-message', self.output)]
                    args = ['exec', *([f'{flag}={path}' for flag, path in flags] if equals else
                                     [str(value) for pair in flags for value in pair]), '-']
                    result = self.run_exec(name, args)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    actual = result.stdout.splitlines()[1:]
                    start = actual.index('--')
                    end = actual.index('--', start + 1)
                    mounts = actual[start + 1:end]
                    self.assertIn(f'--expose={self.schema}', mounts)
                    self.assertIn(f'--share={self.output}', mounts)
                    self.assertNotIn(f'--share={self.base}', mounts)
                    self.assertEqual(actual[-len(args):], args)
                    self.assertEqual(self.output.read_text(), 'keep existing contents')

    def test_missing_output_is_created_and_relative_paths_are_resolved(self):
        schema = self.project / 'schema.json'
        schema.write_text('{}')
        result = self.run_exec('codex-guix', ['exec', '--output-schema', 'schema.json',
                                            '--output-last-message', 'result.json'])
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn(f'--expose={schema}', result.stdout.splitlines())
        self.assertIn(f'--share={self.project / "result.json"}', result.stdout.splitlines())
        self.assertTrue((self.project / 'result.json').is_file())

    def test_invalid_file_options_do_not_launch_guix(self):
        for args in (['--output-schema'], ['--output-schema='],
                     ['--output-schema', str(self.base / 'missing')],
                     ['--output-last-message', str(self.base)]):
            with self.subTest(args=args):
                result = self.run_exec('codex-guix', ['exec', *args])
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual(result.stdout, '')

    def test_prompt_after_separator_is_not_interpreted_as_a_file_option(self):
        args = ['exec', '--', '--output-schema=prompt']
        result = self.run_exec('codex-guix', args)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.splitlines()[-len(args):], args)
        self.assertNotIn('--expose=', result.stdout)


if __name__ == '__main__':
    unittest.main()
