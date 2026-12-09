import math, os
import cairo
import numpy as np
from PIL import Image

WIDTH, HEIGHT, SCALE = 1600, 96, 2
TARGET = os.path.join(os.path.dirname(os.path.abspath(__file__)), "../public/scenery/edge.webp")


def wave(x, phase):
    turn = 2 * math.pi * x / WIDTH
    return 0.5 + 0.22 * math.sin(2 * turn + phase) + 0.16 * math.sin(5 * turn + 2 * phase) + 0.12 * math.sin(11 * turn + phase)


def blade(context, x, base, height, bend, width):
    context.move_to(x - width, base)
    context.curve_to(x - width * 0.6, base - height * 0.5, x + bend * 0.4, base - height * 0.8, x + bend, base - height)
    context.curve_to(x + bend * 0.5, base - height * 0.7, x + width, base - height * 0.4, x + width, base)
    context.close_path()
    context.fill()


def layer(context, random, count, floor, reach, alpha, phase):
    context.set_source_rgba(0, 0, 0, alpha)
    for x in random.uniform(0, WIDTH, count):
        height = floor + reach * wave(x, phase) * random.uniform(0.45, 1.15)
        bend = random.normal(2, 6)
        width = random.uniform(1, 2.2)
        for shift in (-WIDTH, 0, WIDTH):
            blade(context, x + shift, HEIGHT + 2, height, bend, width)


def main():
    random = np.random.default_rng(12)
    surface = cairo.ImageSurface(cairo.FORMAT_ARGB32, WIDTH * SCALE, HEIGHT * SCALE)
    context = cairo.Context(surface)
    context.scale(SCALE, SCALE)
    layer(context, random, 2600, 26, 62, 0.28, 0.4)
    layer(context, random, 2600, 18, 48, 0.55, 1.7)
    layer(context, random, 3000, 10, 36, 1, 3.1)
    surface.flush()
    cover = np.ndarray((HEIGHT * SCALE, WIDTH * SCALE, 4), np.uint8, surface.get_data())[..., 3] / 255
    rows = np.linspace(0, 1, HEIGHT * SCALE)[:, None]
    cover = 1 - (1 - cover) * (1 - np.clip((rows - 0.45) / 0.5, 0, 1) ** 1.6)
    image = np.zeros((HEIGHT * SCALE, WIDTH * SCALE, 4), np.uint8)
    image[..., 3] = (1 - cover) * 255
    Image.fromarray(image, "RGBA").resize((WIDTH * 3 // 2, HEIGHT * 3 // 2), Image.LANCZOS).save(TARGET, quality=40, alpha_quality=60, method=6)


main()
