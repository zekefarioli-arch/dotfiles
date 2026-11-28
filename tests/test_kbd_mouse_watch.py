"""Tests for kbd-mouse-watch: reading xinput's raw motion events.

Run from the repo root:  python3 -m unittest discover -s tests -v
The loop itself needs a live X session and xinput, so only the pure parts are tested here.
"""
import importlib.machinery
import importlib.util
import os
import sys
import unittest

sys.dont_write_bytecode = True
REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
PATH = os.path.join(REPO, "bin", ".local", "bin", "kbd-mouse-watch")
_loader = importlib.machinery.SourceFileLoader("kbd_mouse_watch", PATH)
_spec = importlib.util.spec_from_loader("kbd_mouse_watch", _loader)
kmw = importlib.util.module_from_spec(_spec)
_loader.exec_module(kmw)

RAW_MOTION = """EVENT type 17 (RawMotion)
\tdevice: 2 (11)
\ttime:   1234
\tdetail: 0
\tvaluators:
\t     0: 1.00 (1.00)
"""
RAW_BUTTON = """EVENT type 15 (RawButtonPress)
\tdevice: 2 (11)
\ttime:   1240
"""


def sources(text):
    p = kmw.RawMotionParser()
    return [s for s in (p.feed(line) for line in text.splitlines()) if s is not None]


class RawMotionParser(unittest.TestCase):
    def test_motion_gives_the_source_device(self):
        self.assertEqual(sources(RAW_MOTION), [11])

    def test_other_events_are_ignored(self):
        self.assertEqual(sources(RAW_BUTTON), [])

    def test_two_events_in_a_row(self):
        self.assertEqual(sources(RAW_MOTION + RAW_BUTTON + RAW_MOTION.replace("(11)", "(9)")), [11, 9])


if __name__ == "__main__":
    unittest.main()
