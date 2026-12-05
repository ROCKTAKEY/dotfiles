import json
import os
from pathlib import Path
import sys
import tomllib


def toml_value(value):
    if isinstance(value, dict):
        return '{' + ', '.join(json.dumps(k) + ' = ' + toml_value(v)
                               for k, v in value.items()) + '}'
    if isinstance(value, list):
        return '[' + ', '.join(toml_value(v) for v in value) + ']'
    if isinstance(value, (str, bool, int, float)):
        return json.dumps(value, ensure_ascii=False)
    raise TypeError(f'Unsupported profile value: {type(value).__name__}')


with Path(sys.argv[1]).open('rb') as profile_file:
    profile = tomllib.load(profile_file)

# Codex 0.160 rejects --profile for app-server. Keep the user's profile as the
# source of truth. The mounted requirements constrain session overrides.
# https://github.com/openai/codex/blob/rust-v0.160.0/codex-rs/cli/src/main.rs
arguments = ['codex', '--no-daemon']
forwarded_arguments = sys.argv[2:]
# Clap's global -c arguments after a subcommand replace those before it.
# Keep both the profile and T3's overrides on the app-server side.
if forwarded_arguments[:1] == ['app-server']:
    arguments.append('app-server')
    forwarded_arguments = forwarded_arguments[1:]
for key, value in profile.items():
    arguments.extend(['-c', key + '=' + toml_value(value)])
command = [*arguments, *forwarded_arguments]
if sys.argv[2:3] == ['app-server'] and not any(
        arg in {'--help', '-h', '--print-startup-config', 'generate-json-schema',
                'generate-ts', 'daemon', 'proxy'} for arg in forwarded_arguments):
    bridge = Path(sys.argv[1]).resolve().with_name('app_server_policy.py')
    os.execv(sys.executable, [sys.executable, str(bridge), *command])
os.execvp('codex', command)
