"""Exercise the repository's shell definitions with disposable host and project state."""
import os
from pathlib import Path
import pwd
import shutil
import socket
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor


T3_VARIABLES = (
    "T3_MCP_BEARER_TOKEN", "T3_MCP_URL", "T3_ACP_MCP_AUTHORIZATION",
    "T3_ACP_MCP_ENDPOINT", "T3_ACP_MCP_NODE", "T3_ACP_MCP_ENTRYPOINT",
    "T3CODE_HOME", "T3CODE_LOG_WS_EVENTS",
)


def exercise_profiles(guix, fj):
    home = Path.home()
    runtime = Path(os.environ["XDG_RUNTIME_DIR"])
    runtime.mkdir(parents=True, exist_ok=True)
    for directory in [".codex", ".agents", ".t3/userdata/attachments",
                      ".config/gh", ".config/glab-cli", "project-a", "project-b"]:
        (home / directory).mkdir(parents=True)
    for file in [".ssh/known_hosts", ".ssh/ai", ".ssh/ai.pub", ".config/git/config",
                 ".config/git/ignore", ".config/git/config.codex.local"]:
        path = home / file
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(path.name)

    # Use the same keybox layout as the host, even when GPG defaults to keyboxd.
    (home / ".gnupg").mkdir(mode=0o700)
    (home / ".gnupg/pubring.kbx").touch()
    subprocess.run(["gpg", "--batch", "--passphrase", "", "--quick-gen-key",
                    "Fixture <test@example.invalid>", "ed25519", "sign", "0"], check=True)

    def run(profiles, command, project="project-a"):
        return subprocess.check_output(
            [guix, "extra-profile", "shell", "agent", *profiles, "--", "--", *command],
            cwd=home / project, text=True, timeout=90)

    (home / ".agents/AGENTS.md").write_text("fixture instructions")
    (home / ".codex/AGENTS.md").symlink_to("../.agents/AGENTS.md")
    (home / "dotfiles/probe").touch()
    (home / "dotfiles/subproject").mkdir()
    # Model Stow links to files also mounted individually by the agent profile.
    for name in ("config", "ignore"):
        path = home / ".config/git" / name
        path.rename(home / "dotfiles" / name)
        path.symlink_to(home / "dotfiles" / name)

    # HOME launches edit the actual host files, including the personal Git
    # configuration that is replaced by config.codex.local in projects.
    editable = ("dotfiles/probe", ".config/git/config", ".config/git/ignore",
                ".config/git/config.local", ".ssh/known_hosts", ".ssh/ai",
                ".ssh/ai.pub", ".gnupg/probe")
    (home / ".config/git/config.local").touch()
    (home / ".gnupg/probe").touch()
    (home / ".t3/userdata/attachments/probe").touch()

    def check_read_only(profiles, project, *paths):
        run(profiles, [sys.executable, "-c", """
import errno, sys
from pathlib import Path
for name in sys.argv[1:]:
    path = Path.home() / name
    assert path.is_file(), path
    try:
        path.open('ab').close()
    except OSError as error:
        assert error.errno == errno.EROFS, error
    else:
        raise AssertionError(f'{path} is writable')
""", *paths], project=project)

    for provider in ("opencode", "codex"):
        run([provider, "t3code"], [sys.executable, "-c", """
import sys
from pathlib import Path
for name in sys.argv[2:]:
    with Path(name).open('a') as file:
        file.write(' ' + sys.argv[1])
""", provider, *editable], project=".")
        for name in editable:
            assert (home / name).read_text().endswith(" " + provider), name
        assert (home / ".config/git/config.codex.local").read_text() == "config.codex.local"
        check_read_only([provider, "t3code"], ".", ".t3/userdata/attachments/probe")
        check_read_only([provider, "t3code"], "project-a", ".t3/userdata/attachments/probe",
                        ".config/git/config.local", ".config/git/config", ".config/git/ignore",
                        ".ssh/known_hosts", ".ssh/ai", ".ssh/ai.pub")

    run(["opencode"], [sys.executable, "-c", """
from pathlib import Path
home = Path.home()
assert (home / '.agents/AGENTS.md').read_text() == 'fixture instructions'
assert (home / '.config/git/config.local').read_text() == 'config.codex.local'
assert not (home / '.codex/AGENTS.md').exists()
assert not (home / 'dotfiles/probe').exists()
(home / '.local/share/opencode/probe').touch()
"""], project="project-b")
    assert (home / ".local/share/opencode/probe").is_file()

    for project in ("project-a", "dotfiles/subproject", "dotfiles"):
        run(["codex"], [sys.executable, "-c", """
from pathlib import Path
home = Path.home()
root = home / 'dotfiles'
Path('project-write').touch()
assert (home / '.codex/AGENTS.md').read_text() == 'fixture instructions'
if Path.cwd() == root:
    (root / 'probe').write_text('edited')
else:
    assert not (root / 'probe').exists()
assert (home / '.config/git/config.local').read_text() == 'config.codex.local'
for name in ('known_hosts', 'ai', 'ai.pub'):
    assert (home / '.ssh' / name).read_text().startswith(name)
"""], project=project)
    assert (home / "dotfiles/probe").read_text() == "edited"

    subprocess.run(["gpgconf", "--kill", "gpg-agent"], check=True)
    for provider, project in (("codex", "project-a"), ("opencode", "project-b"), ("codex", ".")):
        socket_inode = run([provider], [sys.executable, "-c", """
import os, subprocess, sys
from pathlib import Path
print(Path(f'/run/user/{os.getuid()}/gnupg/S.gpg-agent').stat().st_ino)
if Path.cwd() != Path.home():
    assert not list((Path.home() / '.gnupg/private-keys-v1.d').glob('*.key'))
subprocess.run([sys.argv[1], '--batch', '--no-autostart', '--detach-sign',
                '--output', 'proof.sig'], input=b'proof', check=True)
""", shutil.which("gpg")], project=project)
        assert int(socket_inode) == (runtime / "gnupg/S.gpg-agent.extra").stat().st_ino
        subprocess.run(["gpg", "--verify", str(home / project / "proof.sig"), "-"],
                       input=b"proof", check=True)

    # Separate projects have separate private homes. Only shared host state
    # can carry the dummy Forgejo login between them.
    for writer, reader, address in [("codex", "opencode", "writer-a.invalid"),
                                    ("opencode", "codex", "writer-b.invalid")]:
        run([writer], [fj, "-H", "https://" + address, "auth", "add-token", "fixture"])
        addresses = run([reader], [fj, "auth", "list"], project="project-b")
        assert address in addresses.splitlines(), addresses

    run(["codex", "t3code"], [sys.executable, "-c", """
import os
import sys
for name in sys.argv[1:]:
    assert os.environ[name] == name
assert os.environ['GH_TOKEN'] == 'test-token'
assert os.environ['COLORTERM'] == 'truecolor'
assert 'NOT_T3_MCP_BEARER_TOKEN' not in os.environ
assert 'T3CODEX_HOME' not in os.environ
assert 'OTHER_SECRET' not in os.environ
""", *T3_VARIABLES])

    def identify_socket(listener, identity):
        listener.settimeout(90)
        with listener.accept()[0] as connection:
            connection.settimeout(5)
            assert connection.recv(1) == b"?"
            connection.sendall(identity)

    with socket.socket(socket.AF_UNIX) as bus, socket.socket(socket.AF_UNIX) as wayland:
        for listener, name in [(bus, "bus"), (wayland, "wayland-1")]:
            listener.bind(str(runtime / name))
            listener.listen()
        with ThreadPoolExecutor(max_workers=2) as pool:
            responses = [pool.submit(identify_socket, bus, b"B"),
                         pool.submit(identify_socket, wayland, b"W")]
            run(["codex", "virt"], [sys.executable, "-c", """
import os, socket
from pathlib import Path
bus = os.environ['DBUS_SESSION_BUS_ADDRESS'].removeprefix('unix:path=')
wayland = Path(os.environ['XDG_RUNTIME_DIR']) / os.environ['WAYLAND_DISPLAY']
for path, identity in [(bus, b'B'), (str(wayland), b'W')]:
    with socket.socket(socket.AF_UNIX) as client:
        client.settimeout(5)
        client.connect(path)
        client.sendall(b'?')
        assert client.recv(1) == identity
"""])
            for response in responses:
                response.result()


def main():
    home = pwd.getpwuid(os.getuid()).pw_dir
    root = Path(__file__).resolve().parents[3]
    with tempfile.TemporaryDirectory() as temp:
        fixture = Path(temp)
        definitions = fixture / "dotfiles/guix/.config/guix/extra-profiles"
        # The probes are store executables. Only the shell definitions, not the
        # agents' package manifests, are needed in the fixture profile registry.
        shutil.copytree(root / "guix/.config/guix/extra-profiles", definitions,
                        ignore=shutil.ignore_patterns("manifest.scm"))
        (fixture / ".config/guix").mkdir(parents=True)
        (fixture / ".config/guix/extra-profiles").symlink_to(
            Path(home) / definitions.relative_to(fixture))
        guix = shutil.which("guix")
        fj = shutil.which("fj")
        if not guix or not fj:
            raise RuntimeError("guix and fj are required")
        (fixture / ".config/guix/current").symlink_to(Path(guix).parent.parent)
        etc = fixture / "etc"
        etc.mkdir()
        for name in ("passwd", "group", "nsswitch.conf", "services"):
            if (Path("/etc") / name).is_file():
                shutil.copyfile(Path("/etc") / name, etc / name)
        (etc / "resolv.conf").touch()
        (etc / "hosts").write_text("127.0.0.1 localhost\n::1 localhost\n")
        runtime = f"/run/user/{os.getuid()}"
        subprocess.run([
            "bwrap", "--unshare-all", "--die-with-parent", "--new-session",
            "--ro-bind", "/gnu/store", "/gnu/store", "--ro-bind", str(etc), "/etc",
            "--ro-bind", "/bin", "/bin",
            "--ro-bind", "/var/guix", "/var/guix",
            "--tmpfs", "/var/guix/profiles/per-user/" + pwd.getpwuid(os.getuid()).pw_name,
            "--dir", "/var/run/libvirt", "--dir", runtime,
            "--proc", "/proc", "--dev", "/dev", "--tmpfs", "/tmp",
            "--bind", temp, home, "--chdir", home,
            "--ro-bind", str(Path(__file__).resolve()), "/test.py", "--clearenv",
            "--setenv", "HOME", home, "--setenv", "PATH", os.environ["PATH"],
            "--setenv", "XDG_RUNTIME_DIR", runtime, "--setenv", "WAYLAND_DISPLAY", "wayland-1",
            "--setenv", "DBUS_SESSION_BUS_ADDRESS", "unix:path=" + runtime + "/bus",
            *(argument for name in T3_VARIABLES for argument in ("--setenv", name, name)),
            "--setenv", "GH_TOKEN", "test-token",
            "--setenv", "OTHER_SECRET", "excluded",
            "--setenv", "COLORTERM", "truecolor", "--setenv", "T3CODEX_HOME", "excluded",
            "--setenv", "NOT_T3_MCP_BEARER_TOKEN", "excluded",
            sys.executable, "/test.py", guix, fj], check=True)


if __name__ == "__main__":
    if len(sys.argv) == 3:
        exercise_profiles(*sys.argv[1:])
    else:
        main()
