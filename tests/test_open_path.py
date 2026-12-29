import os
import subprocess
import tempfile
import unittest

SCRIPT = os.path.join(os.path.dirname(__file__), "..", "bin", ".local", "bin", "zk-open-path")


def run(arg, home):
    env = dict(os.environ, ZK_OPEN_DRYRUN="1", HOME=home)
    r = subprocess.run([SCRIPT, arg], env=env, capture_output=True, text=True)
    return r.returncode, r.stdout.strip()


class OpenPathTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.home = self.tmp.name
        self.file = os.path.join(self.home, "a b.md".replace(" ", "_"))
        open(self.file, "w").close()

    def tearDown(self):
        self.tmp.cleanup()

    def test_absolute(self):
        self.assertEqual(run(self.file, self.home), (0, self.file))

    def test_tilde_and_line_col(self):
        self.assertEqual(run("~/a_b.md:12:3", self.home), (0, self.file))

    def test_trailing_punctuation(self):
        self.assertEqual(run(self.file + ",", self.home), (0, self.file))

    def test_url_tail_ignored(self):
        self.assertEqual(run("//github.com/x", self.home), (0, ""))

    def test_missing(self):
        self.assertEqual(run("/nonexistent/zz", self.home)[0], 1)


if __name__ == "__main__":
    unittest.main()
