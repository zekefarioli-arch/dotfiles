"""zk-upgrade with a fake agy, a fake release served from files, and no sudo: what each step installs or skips."""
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
        self.nvim = self.tmp / "nvim-linux-x86_64"
        self.install_nvim(self.nvim, "0.12.6")
        self.env = {**os.environ, "PATH": f"{bindir}:{os.environ['PATH']}", "ZK_NVIM_DIR": str(self.nvim),
                    "ZK_NVIM_API": f"file://{self.tmp}/release.json"}

    def install_nvim(self, root, version):
        (root / "bin").mkdir(parents=True)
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


if __name__ == "__main__":
    unittest.main()
