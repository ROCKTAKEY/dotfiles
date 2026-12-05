import json
import os
from pathlib import Path
import select
import shutil
import subprocess
import sys
import tempfile
import tomllib
import unittest


LOCAL = Path(__file__).resolve().parents[3] / 'guix/.local'


def install_profile_bridge(directory):
    (directory / 'app_server_policy.py').write_text(
        'import os, sys\nos.execvp(sys.argv[1], sys.argv[1:])\n'
    )


def network_prefix(guix, inbound_port='auto'):
    return ['shell', 'passt', 'util-linux', '--', 'pasta', '--config-net',
            '--no-map-gw', '--host-lo-to-ns-lo', '-t', f'127.0.0.1/{inbound_port}',
            '-u', 'none', '-T', '3773', '-U', 'none', '--', 'unshare', '--user',
            f'--map-user={os.getuid()}', f'--map-group={os.getgid()}', '--', str(guix)]


class CodexProfilesTest(unittest.TestCase):
    def test_each_instance_uses_its_own_profile(self):
        for name, profiles in (
            ('codex-guix', ['codex']),
            ('codex-guix-gpu', ['codex', 'gpu', 'model']),
            ('codex-guix-virt', ['codex', 'virt']),
            ('codex-with-guix', ['codex', 'guix']),
        ):
            with self.subTest(launcher=name):
                launcher = LOCAL / 'bin' / name
                with tempfile.TemporaryDirectory() as directory:
                    home = Path(directory)
                    guix = home / '.config/guix/current/bin/guix'
                    guix.parent.mkdir(parents=True)
                    guix.write_text('#!/bin/sh\nprintf "%s\\n" "$@"\n')
                    guix.chmod(0o755)
                    (home / '.t3/userdata/logs').mkdir(parents=True)
                    for arguments in (['--version'], ['app-server', '-c', 'model="example with spaces"']):
                        with self.subTest(arguments=arguments):
                            result = subprocess.run(
                                [str(launcher), *arguments],
                                env={**os.environ, 'HOME': str(home)},
                                capture_output=True, text=True, check=True,
                            )
                            self.assertEqual(
                                result.stdout.splitlines(),
                                [*network_prefix(guix), 'extra-profile', 'shell', *profiles, 't3code', '--', '--', 'codex', *arguments],
                            )

    def test_opencode_preserves_t3_environment_and_argument_boundaries(self):
        with tempfile.TemporaryDirectory() as directory:
            home = Path(directory)
            guix = home / '.config/guix/current/bin/guix'
            guix.parent.mkdir(parents=True)
            guix.write_text('#!/bin/sh\nprintf "%s\\n" "$@"\n')
            guix.chmod(0o755)
            cases = [
                (['acp', '--cwd', '/path with spaces'], 'auto'),
                (['serve', '--hostname=127.0.0.1', '--port=43123'], '43123'),
            ]
            for args, inbound_port in cases:
                with self.subTest(args=args):
                    result = subprocess.run(
                        [str(LOCAL / 'bin/opencode-guix'), *args],
                        env={**os.environ, 'HOME': str(home)},
                        capture_output=True, text=True, check=True,
                    )
                    self.assertEqual(
                        result.stdout.splitlines(),
                        [*network_prefix(guix, inbound_port), 'extra-profile', 'shell',
                         'opencode', 't3code', '--', '--', 'opencode', *args],
                    )

    def test_lllmmm_app_server_loads_profile_and_exposes_its_assets(self):
        provider = 'lllmmm'
        instance = {'config': {'binaryPath': str(LOCAL / 'bin' / f'codex-guix-{provider}')}}
        with tempfile.TemporaryDirectory() as directory:
            home = Path(directory)
            profile_dir = home / 'model runtime'
            profile_dir.mkdir()
            install_profile_bridge(profile_dir)
            profile = profile_dir / 'config.toml'
            profile.write_text(f'model = "local model"\nmodel_provider = "{provider}"\n'
                               'model_catalog_json = "' + str(profile_dir / 'models.json') + '"\n'
                               f'[model_providers.{provider}]\nwire_api = "responses"\n'
                               'requires_openai_auth = false\n')
            (home / '.codex').mkdir()
            (home / f'.codex/{provider}.config.toml').symlink_to(profile)
            (home / '.t3/userdata/logs').mkdir(parents=True)
            guix = home / '.config/guix/current/bin/guix'
            guix.parent.mkdir(parents=True)
            guix.write_text('#!/bin/sh\nprintf "%s\\n" "$@" > "$HOME/guix-args"\n'
                            'while [ "$1" != -- ]; do shift; done\nshift\n'
                            'while [ "$1" != -- ]; do shift; done\nshift\nexec "$@"\n')
            guix.chmod(0o755)
            codex = home / 'codex'
            codex.write_text('#!/bin/sh\nprintf "%s" "$CODEX_HOME" > "$HOME/actual-codex-home"\nprintf "%s\\n" "$@"\n')
            codex.chmod(0o755)
            result = subprocess.run(
                [instance['config']['binaryPath'], 'app-server', '-c', 'model="T3 selection"'],
                env={**os.environ, 'HOME': str(home), 'CODEX_HOME': str(home / '.codex'),
                     'PATH': str(home) + os.pathsep + os.environ['PATH']},
                capture_output=True, text=True, check=True,
            )
            guix_args = (home / 'guix-args').read_text().splitlines()
            self.assertEqual(guix_args[:5], ['extra-profile', 'shell', 'codex', 't3code', '--'])
            self.assertIn('--expose=' + str(profile_dir), guix_args)
            isolated_home = home / f'.t3/codex-home/{provider}'
            self.assertIn('--share=' + str(isolated_home) + '=' + str(home / '.codex'), guix_args)
            self.assertEqual((home / 'actual-codex-home').read_text(), '')
            self.assertTrue(isolated_home.is_dir())
            args = result.stdout.splitlines()
            self.assertNotIn('--profile', args)
            self.assertIn('--no-daemon', args)
            overrides = [tomllib.loads(args[i + 1]) for i, a in enumerate(args[:-1]) if a == '-c']
            self.assertIn('model="local model"', args)
            self.assertIn({'model': 'local model'}, overrides)
            self.assertIn({'model_providers': {provider: {'wire_api': 'responses',
                                                       'requires_openai_auth': False}}}, overrides)
            self.assertEqual(args[:2], ['--no-daemon', 'app-server'])
            self.assertEqual(args[-2:], ['-c', 'model="T3 selection"'])

    @unittest.skipUnless(shutil.which('codex'), 'Codex CLI is required for the protocol test')
    def test_app_server_keeps_provider_when_t3_adds_config_arguments(self):
        with tempfile.TemporaryDirectory() as directory:
            home = Path(directory)
            isolated_home = home / 'isolated-state'
            isolated_home.mkdir()
            install_profile_bridge(home)
            (home / 'lllmmm.config.toml').write_text(
                'model_provider="lllmmm"\n[model_providers.lllmmm]\n'
                'name="Local test"\nbase_url="http://127.0.0.1:1/v1"\n'
                'wire_api="responses"\nrequires_openai_auth=false\n')
            process = subprocess.Popen(
                [sys.executable, str(LOCAL / 'bin/codex-lllmm-config.py'),
                 str(home / 'lllmmm.config.toml'), 'app-server', '-c', 'model_reasoning_effort="low"'],
                env={**os.environ, 'CODEX_HOME': str(isolated_home)},
                stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
                text=True,
            )

            def request(request_id, method, params):
                process.stdin.write(json.dumps({'id': request_id, 'method': method,
                                                'params': params}) + '\n')
                process.stdin.flush()
                while True:
                    self.assertTrue(select.select([process.stdout], [], [], 15)[0], method)
                    line = process.stdout.readline()
                    self.assertTrue(line, 'app-server exited')
                    response = json.loads(line)
                    if response.get('id') == request_id:
                        self.assertNotIn('error', response)
                        return response['result']

            try:
                request(1, 'initialize', {'clientInfo': {'name': 'lllmmm-test', 'version': '1'}})
                config = request(2, 'config/read', {})['config']
                self.assertEqual(config.get('model_provider'), 'lllmmm')
                thread = request(3, 'thread/start', {'ephemeral': True, 'cwd': directory,
                                                    'model': 'local-test-model'})
                self.assertEqual(thread['modelProvider'], 'lllmmm')
            finally:
                process.terminate()
                process.wait(timeout=10)
                process.stdin.close()
                process.stdout.close()


if __name__ == '__main__':
    unittest.main()
