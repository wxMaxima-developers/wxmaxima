#!/usr/bin/env python3
"""Tests for same-pixels.py. Run: python3 -m unittest info/screenshots/test_same_pixels.py

Needs Pillow, like the script itself.
"""

import importlib.util
import os
import tempfile
import unittest

from PIL import Image

_spec = importlib.util.spec_from_file_location(
    "same_pixels", os.path.join(os.path.dirname(__file__), "same-pixels.py"))
same_pixels = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(same_pixels)


def frames(count, size=(40, 20)):
    """count frames, each a different shade of grey."""
    return [Image.new("RGB", size, (10 * i, 10 * i, 10 * i))
            for i in range(count)]


class SamePixelsTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()

    def tearDown(self):
        self.dir.cleanup()

    def save(self, name, images, durations=None, **options):
        path = os.path.join(self.dir.name, name)
        if len(images) == 1:
            images[0].save(path, **options)
        else:
            images[0].save(path, save_all=True, append_images=images[1:],
                           duration=durations or [100] * len(images),
                           **options)
        return path

    def test_same_animation_differently_compressed(self):
        a = self.save("a.png", frames(4), compress_level=1)
        b = self.save("b.png", frames(4), compress_level=9)
        self.assertTrue(same_pixels.same_pixels(a, b))

    def test_a_middle_frame_changed(self):
        # ImageMagick's compare called these the same: it reads only the
        # default image, which is the first frame here.
        changed = frames(4)
        changed[2].putpixel((3, 3), (1, 2, 3))
        a = self.save("a.png", frames(4))
        b = self.save("b.png", changed)
        self.assertFalse(same_pixels.same_pixels(a, b))

    def test_a_frame_shown_longer(self):
        a = self.save("a.png", frames(3), [100, 100, 100])
        b = self.save("b.png", frames(3), [100, 700, 100])
        self.assertFalse(same_pixels.same_pixels(a, b))

    def test_a_frame_more(self):
        a = self.save("a.png", frames(3))
        b = self.save("b.png", frames(4))
        self.assertFalse(same_pixels.same_pixels(a, b))

    def test_stills(self):
        a = self.save("a.png", frames(1))
        b = self.save("b.png", frames(1), compress_level=9)
        c = self.save("c.png", frames(1, size=(41, 20)))
        self.assertTrue(same_pixels.same_pixels(a, b))
        self.assertFalse(same_pixels.same_pixels(a, c))

    def test_exit_codes(self):
        a = self.save("a.png", frames(1))
        c = self.save("c.png", frames(2))
        self.assertEqual(same_pixels.main(["", a, a]), 0)
        self.assertEqual(same_pixels.main(["", a, c]), 1)
        self.assertEqual(
            same_pixels.main(["", a, os.path.join(self.dir.name, "none")]), 2)


if __name__ == "__main__":
    unittest.main()
