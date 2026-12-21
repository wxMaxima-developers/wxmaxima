#!/usr/bin/env python3
"""Says whether two screenshots show the same pictures.

Usage: same-pixels.py <image> <image>

Exits with 0 if both have the same frames with the same pixels, shown for
the same time, 1 if they differ, and 2 if one can't be read. The bytes of
the files may differ (another zlib, say); only what is shown counts.

Needs Pillow. ImageMagick's "compare", which the screenshots workflow used
before, reads only the default image of an animated PNG -- the last frame of
an animation made by --screenshot -- so it called an animation unchanged
whose other frames had changed. Comparing every frame is what this script
is for.
"""

import sys

from PIL import Image, ImageChops


def frames(path):
    """Yields (RGBA image, duration in ms) for every frame of the file."""
    with Image.open(path) as image:
        for index in range(getattr(image, "n_frames", 1)):
            image.seek(index)
            yield image.convert("RGBA"), image.info.get("duration")


def same_pixels(first, second):
    """True if both files show the same frames for the same time."""
    a = list(frames(first))
    b = list(frames(second))
    if len(a) != len(b):
        return False
    for (image_a, duration_a), (image_b, duration_b) in zip(a, b):
        if image_a.size != image_b.size or duration_a != duration_b:
            return False
        # The largest difference in each of R, G, B and A must be 0.
        extrema = ImageChops.difference(image_a, image_b).getextrema()
        if any(high for _, high in extrema):
            return False
    return True


def main(argv):
    if len(argv) != 3:
        print(__doc__.strip().splitlines()[2], file=sys.stderr)
        return 2
    try:
        return 0 if same_pixels(argv[1], argv[2]) else 1
    except OSError as error:
        print(f"same-pixels.py: {error}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv))
