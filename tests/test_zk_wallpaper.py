"""zk-wallpaper with a fake xrandr and feh: what it paints for each monitor and what it saves."""
import os
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[1] / "bin/.local/bin/zk-wallpaper"


class TestZkWallpaper(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        bindir = self.tmp / "bin"
        bindir.mkdir()
        self.fake(bindir / "xrandr", 'printf "Monitors: 2\\n 0: +*HDMI-1 1920/1x1080/1+0+0  HDMI-1\\n 1: +DP-1 1920/1x1080/1+1920+0  DP-1\\n"')
        self.fake(bindir / "feh", f'printf "%s\\n" "$@" > {self.tmp}/feh.args')
        self.fake(bindir / "xsetroot", f'echo solid > {self.tmp}/xsetroot')
        self.walls = self.tmp / "walls"
        self.walls.mkdir()
        for name in ("a.jpg", "b.png", "dark-forest.jpg", "dark-waves.jpg"):
            (self.walls / name).write_bytes(b"x")
        self.env = {**os.environ, "PATH": f"{bindir}:{os.environ['PATH']}", "ZK_WALLPAPER_DIR": str(self.walls),
                    "ZK_WALLPAPER_CONF": str(self.tmp / "conf/images")}

    def fake(self, path, body):
        path.write_text("#!/bin/sh\n" + body + "\n")
        path.chmod(path.stat().st_mode | stat.S_IEXEC)

    def run_zk(self, *args):
        return subprocess.run([str(SCRIPT), *args], env=self.env, capture_output=True, text=True)

    def painted(self):
        return (self.tmp / "feh.args").read_text().split()

    def test_apply_without_a_choice_uses_the_old_defaults(self):
        self.assertEqual(self.run_zk("apply").returncode, 0)
        self.assertEqual(self.painted(), ["--no-fehbg", "--bg-fill", f"{self.walls}/dark-forest.jpg", f"{self.walls}/dark-waves.jpg"])

    def test_set_changes_only_that_monitor_and_saves_it(self):
        self.run_zk("set", "2", str(self.walls / "a.jpg"))
        self.assertEqual(self.painted()[2:], [f"{self.walls}/dark-forest.jpg", str(self.walls / "a.jpg")])
        self.assertEqual((self.tmp / "conf/images").read_text().split()[1], str(self.walls / "a.jpg"))

    def test_apply_repaints_the_saved_choice(self):
        self.run_zk("set", "1", str(self.walls / "b.png"))
        (self.tmp / "feh.args").unlink()
        self.run_zk("apply")
        self.assertEqual(self.painted()[2], str(self.walls / "b.png"))

    def test_random_gives_each_monitor_an_image_from_the_folder(self):
        self.run_zk("random")
        shown = self.painted()[2:]
        self.assertEqual(len(shown), 2)
        self.assertTrue(all(Path(p).parent == self.walls for p in shown))

    def test_a_monitor_that_does_not_exist_is_an_error(self):
        r = self.run_zk("set", "3", str(self.walls / "a.jpg"))
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("does not exist", r.stderr)

    def test_a_missing_image_falls_back_to_a_plain_background(self):
        (self.tmp / "conf").mkdir()
        (self.tmp / "conf/images").write_text(f"{self.walls}/gone.jpg\n")
        self.assertNotEqual(self.run_zk("apply").returncode, 0)
        self.assertTrue((self.tmp / "xsetroot").exists())


if __name__ == "__main__":
    unittest.main()
