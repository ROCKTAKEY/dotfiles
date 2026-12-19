import os
from pathlib import Path
import subprocess
import tempfile
import unittest

LOCAL = Path(__file__).resolve().parents[3] / 'guix/.local'
LAUNCHERS = ('codex-guix', 'codex-guix-gpu', 'codex-guix-virt',
             'codex-with-guix', 'codex-guix-lllmmm')


class ProjectLaunchTest(unittest.TestCase):
    def setUp(self):
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.base = Path(self.directory.name)
        self.home = self.base / 'home'
        self.project = self.home / 'project with spaces'
        self.project.mkdir(parents=True)
        (self.home / '.t3/userdata/logs').mkdir(parents=True)
        guix = self.home / '.config/guix/current/bin/guix'
        guix.parent.mkdir(parents=True)
        guix.write_text('#!/bin/sh\n'
                        'if [ "$1" = shell ]; then\n'
                        '  for arg in shell passt util-linux -- pasta --config-net --no-map-gw '
                        '--host-lo-to-ns-lo -t 127.0.0.1/auto -u none -T 3773 -U none -- '
                        'unshare --user --map-user="$(id -u)" --map-group="$(id -g)" --; do\n'
                        '    [ "$1" = "$arg" ] || exit 1\n'
                        '    shift\n'
                        '  done\n'
                        '  exec "$@"\n'
                        'fi\n'
                        'test "${GH_TOKEN-}" = "${EXPECTED_TOKEN-}" || exit 2\n'
                        'pwd -P\nprintf "%s\\n" "$@"\n')
        guix.chmod(0o755)
        (self.home / '.codex').mkdir()
        (self.home / '.codex/lllmmm.config.toml').write_text('model="test"\n')
        self.env = {k: v for k, v in os.environ.items()
                    if k != 'CODEX_PROJECT_DIRECTORY'}
        self.env['HOME'] = str(self.home)
        self.env.pop('GH_TOKEN', None)
        self.env['DBUS_SESSION_BUS_ADDRESS'] = 'unix:path=' + str(self.home / 'no-bus')

    def launch(self, name, cwd, project=None):
        env = self.env.copy()
        if project is not None:
            env['CODEX_PROJECT_DIRECTORY'] = str(project)
        return subprocess.run([str(LOCAL / 'bin' / name), 'app-server',
                               '-c', 'model="with spaces"'],
                              cwd=cwd, env=env, text=True, capture_output=True)

    def test_github_token_is_optional_and_kept_out_of_arguments_and_logs(self):
        gh = self.home / 'gh'
        gh.write_text('#!/bin/sh\n[ "$*" = "auth token -h github.com -u ROCKTAKEY" ] || exit 1\n'
                      'echo dummy-token\nexit "${GH_EXIT:-0}"\n')
        gh.chmod(0o755)
        self.env['PATH'] = str(self.home) + os.pathsep + self.env['PATH']
        for status, expected in [('0', 'dummy-token'), ('1', '')]:
            self.env.update(GH_EXIT=status, EXPECTED_TOKEN=expected, GH_TOKEN='wrong-account')
            result = self.launch('codex-guix', self.project)
            self.assertEqual(result.returncode, 0, result.stderr)
            log = self.home / '.t3/userdata/logs/codex-guix.stderr.log'
            self.assertNotIn('dummy-token', result.stdout + result.stderr + log.read_text())

    def test_network_wrapper_and_other_providers_do_not_query_github(self):
        gh = self.home / 'gh'
        gh.write_text('#!/bin/sh\ntouch "$HOME/gh-called"\n')
        gh.chmod(0o755)
        self.env['PATH'] = str(self.home) + os.pathsep + self.env['PATH']
        for args in [('guix-provider-network', 'extra-profile', 'shell', 'codex', 't3code'),
                     ('opencode-guix', 'acp'), ('codex-guix-lllmmm', '--version')]:
            with self.subTest(command=args):
                (self.home / 'gh-called').unlink(missing_ok=True)
                subprocess.run([LOCAL / 'bin' / args[0], *args[1:]], env=self.env,
                               cwd=self.project, check=True, capture_output=True)
                self.assertFalse((self.home / 'gh-called').exists())

    def test_home_launches_guix(self):
        alias = self.base / 'home-alias'
        alias.symlink_to(self.home)
        for name in LAUNCHERS:
            for cwd, project in ((self.home, None), (alias, None),
                                 (self.project, self.home)):
                with self.subTest(launcher=name, cwd=cwd, project=project):
                    result = self.launch(name, cwd, project)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual(result.stdout.splitlines()[0], str(self.home))

    def test_home_ancestors_never_launch_guix(self):
        for name in LAUNCHERS:
            for cwd in (self.base, Path('/')):
                with self.subTest(launcher=name, cwd=cwd):
                    result = self.launch(name, cwd)
                    self.assertNotEqual(result.returncode, 0)
                    self.assertEqual(result.stdout, '')
                    self.assertIn('CODEX_PROJECT_DIRECTORY', result.stderr)

    def test_explicit_project_is_selected_before_guix_starts(self):
        for name in LAUNCHERS:
            with self.subTest(launcher=name):
                result = self.launch(name, self.home, self.project)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout.splitlines()[0], str(self.project))
                self.assertEqual(result.stdout.splitlines()[-3:],
                                 ['app-server', '-c', 'model="with spaces"'])

    def test_project_cwd_remains_supported(self):
        for name in LAUNCHERS:
            with self.subTest(launcher=name):
                result = self.launch(name, self.project)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout.splitlines()[0], str(self.project))

    def test_invalid_explicit_project_cannot_fall_back_to_cwd(self):
        for project in ('', 'relative', self.home / 'missing'):
            result = self.launch('codex-guix', self.project, project)
            self.assertNotEqual(result.returncode, 0)
            self.assertEqual(result.stdout, '')


if __name__ == '__main__':
    unittest.main()
