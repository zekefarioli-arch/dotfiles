import os
import subprocess
import tempfile
import time
import unittest

SCRIPT = os.path.join(os.path.dirname(__file__), "..", "bin", ".local", "bin", "fotos")


class FotosTest(unittest.TestCase):
    """busctl, pcmanfm and notify-send are fakes: no phone, no window."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.dir = self.tmp.name
        self.mount = os.path.join(self.dir, "mount")
        self.camera = os.path.join(self.mount, "storage/emulated/0/DCIM/Camera")
        self.out = os.path.join(self.dir, "opened")
        self.fake("busctl", f'echo "$*" >> "{self.dir}/calls"\necho \'s "{self.mount}"\'')
        self.fake("pcmanfm", f'echo "$1" > "{self.out}.tmp"; mv "{self.out}.tmp" "{self.out}"; sleep 3')
        self.fake("notify-send", "exit 0")

    def fake(self, name, body):
        path = os.path.join(self.dir, name)
        with open(path, "w") as f:
            f.write("#!/bin/sh\n" + body + "\n")
        os.chmod(path, 0o755)

    def configure(self):
        os.makedirs(os.path.join(self.dir, "fotos"))
        with open(os.path.join(self.dir, "fotos", "device"), "w") as f:
            f.write("abc123\n")

    def run_script(self):
        env = dict(os.environ, PATH=self.dir + ":" + os.environ["PATH"], XDG_CONFIG_HOME=self.dir)
        return subprocess.run([SCRIPT], env=env, capture_output=True, text=True)

    def test_opens_the_camera_folder_without_waiting(self):
        self.configure()
        os.makedirs(self.camera)
        start = time.monotonic()
        self.assertEqual(self.run_script().returncode, 0)
        self.assertLess(time.monotonic() - start, 2)
        while not os.path.exists(self.out) and time.monotonic() - start < 5:
            time.sleep(0.05)
        with open(self.out) as f:
            self.assertEqual(f.read().strip(), self.camera)
        with open(os.path.join(self.dir, "calls")) as f:
            self.assertIn("/devices/abc123/sftp", f.read())

    def test_phone_away(self):
        self.configure()
        r = self.run_script()
        self.assertEqual(r.returncode, 1)
        self.assertIn("Cannot reach", r.stderr)
        self.assertFalse(os.path.exists(self.out))

    def test_no_phone_id(self):
        r = self.run_script()
        self.assertEqual(r.returncode, 1)
        self.assertIn("No phone id", r.stderr)


if __name__ == "__main__":
    unittest.main()
