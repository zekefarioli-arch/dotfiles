"""zk-upgrade with fake agy, wezterm, apt, sudo and dpkg-query and releases served from files: what each step installs or skips."""
import hashlib
import json
import os
import subprocess
import tarfile
import tempfile
import unittest
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[1] / "bin/.local/bin/zk-upgrade"


def nvim_stub(version):
    return f'#!/bin/sh\necho "NVIM v{version}"\n'


class TestZkUpgrade(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        bindir = self.tmp / "bin"
        bindir.mkdir()
        agy = bindir / "agy"
        agy.write_text(f'#!/bin/sh\nif [ "$1" = --version ]; then echo 1.5.29; else echo "$@" >> {self.tmp}/agy.calls; fi\n')
        agy.chmod(0o755)
        self.fake(bindir / "sudo", 'exec "$@"')
        self.fake(bindir / "apt", f'echo "$@" >> {self.tmp}/apt.calls')
        self.fake(bindir / "wezterm", 'echo "wezterm 20261126-084800-c41674ce"')
        self.fake(bindir / "dpkg-query", f'cat {self.tmp}/sunshine.version')
        self.sunshine_version = "2026.914.233613-1+ubuntu26.04"
        self.state = self.tmp / "state"
        self.nvim = self.tmp / "nvim-linux-x86_64"
        self.install_nvim(self.nvim, "0.12.6")
        self.env = {**os.environ, "PATH": f"{bindir}:{os.environ['PATH']}", "ZK_NVIM_DIR": str(self.nvim),
                    "ZK_NVIM_API": f"file://{self.tmp}/release.json", "ZK_STATE_DIR": str(self.state),
                    "ZK_OS_VERSION_ID": "26.04", "ZK_WEZTERM_API": f"file://{self.tmp}/wezterm.json",
                    "ZK_SUNSHINE_API": f"file://{self.tmp}/sunshine.json"}
        # by default every program is up to date, so each test only changes the one it is about
        self.release("0.12.6")
        self.wezterm_release(b"nightly-1", installed=b"nightly-1")
        self.sunshine_release("2026.914.233613-1+ubuntu26.04")

    def fake(self, path, body):
        path.write_text(f"#!/bin/sh\n{body}\n")
        path.chmod(0o755)

    def wezterm_release(self, content, installed=None, digest=None):
        """Publish a nightly whose .deb is `content`; `installed` is the .deb already recorded as installed."""
        deb = self.tmp / "wezterm.deb"
        deb.write_bytes(content)
        (self.tmp / "wezterm.json").write_text(json.dumps({"tag_name": "nightly", "assets": [
            {"name": "wezterm-nightly.Ubuntu26.04.deb", "browser_download_url": f"file://{deb}",
             "digest": f"sha256:{digest or hashlib.sha256(content).hexdigest()}"}]}))
        if installed is not None:
            self.state.mkdir(exist_ok=True)
            (self.state / "wezterm.deb").write_bytes(installed)

    def sunshine_release(self, version, installed=None):
        deb = self.tmp / "sunshine.deb"
        deb.write_bytes(b"sunshine " + version.encode())
        name = f"sunshine_{version}_amd64.deb"
        (self.tmp / "sunshine.json").write_text(json.dumps({"tag_name": "v1", "assets": [
            {"name": "sunshine_1+debiantrixie_amd64.deb", "browser_download_url": "file:///nonexistent", "digest": "sha256:0"},
            {"name": name, "browser_download_url": f"file://{deb}",
             "digest": f"sha256:{hashlib.sha256(deb.read_bytes()).hexdigest()}"}]}))
        (self.tmp / "sunshine.version").write_text(installed or version)

    def apt_calls(self):
        f = self.tmp / "apt.calls"
        return f.read_text().splitlines() if f.exists() else []

    def install_nvim(self, root, version):
        (root / "bin").mkdir(parents=True, exist_ok=True)
        f = root / "bin/nvim"
        f.write_text(nvim_stub(version))
        f.chmod(0o755)

    def release(self, version, digest=None):
        """Publish a fake release `version`; the digest is the real one unless `digest` is given."""
        src = self.tmp / "src"
        self.install_nvim(src / "nvim-linux-x86_64", version)
        tar = self.tmp / "nvim.tar.gz"
        with tarfile.open(tar, "w:gz") as t:
            t.add(src / "nvim-linux-x86_64", arcname="nvim-linux-x86_64")
        real = hashlib.sha256(tar.read_bytes()).hexdigest()
        (self.tmp / "release.json").write_text(json.dumps({"tag_name": f"v{version}", "assets": [
            {"name": "nvim-linux-x86_64.tar.gz", "browser_download_url": f"file://{tar}",
             "digest": f"sha256:{digest or real}"}]}))

    def run_script(self, *args, stdin=""):
        return subprocess.run([str(SCRIPT), "--no-apt", *args], env=self.env, input=stdin,
                              capture_output=True, text=True)

    def nvim_version(self):
        return subprocess.run([str(self.nvim / "bin/nvim")], capture_output=True, text=True).stdout.strip()

    def test_check_installs_nothing_and_does_not_call_agy_update(self):
        self.release("0.12.7")
        r = self.run_script("--check")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("installed: 0.12.6, latest: 0.12.7", r.stdout)
        self.assertEqual(self.nvim_version(), "NVIM v0.12.6")
        self.assertFalse((self.tmp / "agy.calls").exists())

    def test_patch_update_installs_and_keeps_old_copy(self):
        self.release("0.12.7")
        r = self.run_script()
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.nvim_version(), "NVIM v0.12.7")
        self.assertTrue((self.tmp / "nvim-linux-x86_64.old/bin/nvim").exists())
        self.assertEqual((self.tmp / "agy.calls").read_text().strip(), "update")

    def test_up_to_date_changes_nothing(self):
        self.release("0.12.6")
        r = self.run_script()
        self.assertIn("up to date", r.stdout)
        self.assertFalse((self.tmp / "nvim-linux-x86_64.old").exists())

    def test_minor_jump_asks_and_skips_on_no(self):
        self.release("0.13.0")
        r = self.run_script(stdin="n\n")
        self.assertIn("skipped", r.stdout)
        self.assertEqual(self.nvim_version(), "NVIM v0.12.6")

    def test_minor_jump_with_yes_flag_installs(self):
        self.release("0.13.0")
        r = self.run_script("-y")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.nvim_version(), "NVIM v0.13.0")

    def test_bad_checksum_installs_nothing_and_fails_only_that_step(self):
        self.release("0.12.7", digest="0" * 64)
        r = self.run_script()
        self.assertEqual(r.returncode, 1)
        self.assertIn("checksum mismatch", r.stdout)
        self.assertIn("failed: nvim", r.stderr)
        self.assertEqual(self.nvim_version(), "NVIM v0.12.6")
        self.assertEqual((self.tmp / "agy.calls").read_text().strip(), "update")  # agy ran before it

    def test_wezterm_first_run_installs_the_nightly_and_records_it(self):
        self.wezterm_release(b"nightly-2")
        (self.state / "wezterm.deb").unlink()  # nothing recorded yet
        self.assertIn("not recorded", self.run_script("--check").stdout)
        self.assertEqual(self.apt_calls(), [])
        r = self.run_script()
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(len(self.apt_calls()), 1)
        self.assertTrue(self.apt_calls()[0].startswith("install ") and self.apt_calls()[0].endswith("wezterm.deb"))
        self.assertEqual((self.state / "wezterm.deb").read_bytes(), b"nightly-2")
        self.assertIn("up to date", self.run_script().stdout.split("== wezterm")[1])
        self.assertEqual(len(self.apt_calls()), 1)

    def test_wezterm_new_nightly_keeps_the_previous_deb(self):
        self.wezterm_release(b"nightly-2", installed=b"nightly-1")
        self.assertIn("newer nightly", self.run_script("--check").stdout)
        r = self.run_script()
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual((self.state / "wezterm.deb").read_bytes(), b"nightly-2")
        self.assertEqual((self.state / "wezterm-previous.deb").read_bytes(), b"nightly-1")

    def test_wezterm_bad_checksum_does_not_call_apt(self):
        self.wezterm_release(b"nightly-2", installed=b"nightly-1", digest="0" * 64)
        r = self.run_script()
        self.assertEqual(r.returncode, 1)
        self.assertIn("failed: wezterm", r.stderr)
        self.assertEqual(self.apt_calls(), [])
        self.assertEqual((self.state / "wezterm.deb").read_bytes(), b"nightly-1")

    def test_sunshine_newer_version_installs_and_prints_the_restart_command(self):
        self.sunshine_release("2026.1001.100000-1+ubuntu26.04", installed="2026.914.233613-1+ubuntu26.04")
        r = self.run_script()
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(len(self.apt_calls()), 1)
        self.assertIn("systemctl --user restart app-dev.lizardbyte.app.Sunshine.service", r.stdout)

    def test_sunshine_check_and_same_version_install_nothing(self):
        self.sunshine_release("2026.1001.100000-1+ubuntu26.04", installed="2026.914.233613-1+ubuntu26.04")
        self.assertIn("latest: 2026.1001.100000", self.run_script("--check").stdout)
        self.sunshine_release("2026.914.233613-1+ubuntu26.04")
        self.assertIn("up to date", self.run_script().stdout.split("== sunshine")[1])
        self.assertEqual(self.apt_calls(), [])

    def test_apt_step_runs_update_and_upgrade_through_sudo(self):
        r = subprocess.run([str(SCRIPT)], env=self.env, capture_output=True, text=True)
        self.assertEqual(self.apt_calls()[:2], ["update", "upgrade"], r.stderr)


if __name__ == "__main__":
    unittest.main()
