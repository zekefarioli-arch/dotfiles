"""Tests for monitor-flash: the geometry it is given and the fade of the frame.

Run from the repo root:  python3 -m unittest discover -s tests -v
Drawing needs a compositor and a screen, so only the pure parts are tested here.
"""
import importlib.machinery
import importlib.util
import os
import sys
import unittest

sys.dont_write_bytecode = True
REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
PATH = os.path.join(REPO, "bin", ".local", "bin", "monitor-flash")
_loader = importlib.machinery.SourceFileLoader("monitor_flash", PATH)
_spec = importlib.util.spec_from_loader("monitor_flash", _loader)
mf = importlib.util.module_from_spec(_spec)
_loader.exec_module(mf)


class ParseGeometry(unittest.TestCase):
    def test_four_integers(self):
        self.assertEqual(mf.parse_geometry(["1920", "0", "2560", "1440"]), (1920, 0, 2560, 1440, 3200, 720))

    def test_pointer_position_is_taken_when_given(self):
        self.assertEqual(mf.parse_geometry(["0", "0", "1920", "1080", "100", "200"]), (0, 0, 1920, 1080, 100, 200))

    def test_five_arguments_are_rejected(self):
        with self.assertRaises(ValueError):
            mf.parse_geometry(["0", "0", "1920", "1080", "100"])

    def test_negative_origin_is_allowed(self):
        self.assertEqual(mf.parse_geometry(["-1920", "0", "1920", "1080"]), (-1920, 0, 1920, 1080, -960, 540))

    def test_wrong_count(self):
        with self.assertRaises(ValueError):
            mf.parse_geometry(["0", "0", "1920"])

    def test_not_a_number(self):
        with self.assertRaises(ValueError):
            mf.parse_geometry(["0", "0", "wide", "1080"])

    def test_empty_monitor(self):
        with self.assertRaises(ValueError):
            mf.parse_geometry(["0", "0", "0", "1080"])


class Fade(unittest.TestCase):
    def test_visible_while_held(self):
        self.assertEqual(mf.alpha_at(0), 1.0)
        self.assertEqual(mf.alpha_at(mf.HOLD_MS), 1.0)

    def test_fades_to_nothing(self):
        self.assertEqual(mf.alpha_at(mf.HOLD_MS + mf.FADE_MS), 0.0)
        self.assertEqual(mf.alpha_at(10_000), 0.0)

    def test_find_mode_holds_and_fades_on_its_own_times(self):
        self.assertEqual(mf.alpha_at(mf.FIND_HOLD_MS, mf.FIND_HOLD_MS, mf.FIND_FADE_MS), 1.0)
        self.assertAlmostEqual(mf.alpha_at(mf.FIND_HOLD_MS + mf.FIND_FADE_MS / 2, mf.FIND_HOLD_MS, mf.FIND_FADE_MS), 0.5)
        self.assertEqual(mf.alpha_at(mf.FIND_HOLD_MS + mf.FIND_FADE_MS, mf.FIND_HOLD_MS, mf.FIND_FADE_MS), 0.0)

    def test_halfway(self):
        self.assertAlmostEqual(mf.alpha_at(mf.HOLD_MS + mf.FADE_MS / 2), 0.5)


class Cli(unittest.TestCase):
    def test_bad_arguments_exit_2_without_touching_the_screen(self):
        self.assertEqual(mf.main(["1", "2"]), 2)
        self.assertEqual(mf.main(["--find", "1", "2"]), 2)


class FollowAlpha(unittest.TestCase):
    def test_visible_while_moving_then_fades_out(self):
        self.assertEqual(mf.follow_alpha(0), 1.0)
        self.assertEqual(mf.follow_alpha(mf.FOLLOW_IDLE_MS), 1.0)
        self.assertLess(mf.follow_alpha(mf.FOLLOW_IDLE_MS + mf.FOLLOW_FADE_MS // 2), 1.0)
        self.assertEqual(mf.follow_alpha(mf.FOLLOW_IDLE_MS + mf.FOLLOW_FADE_MS), 0.0)


if __name__ == "__main__":
    unittest.main()
