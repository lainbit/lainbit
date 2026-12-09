import math
import os
import sys

import cairo
import numpy as np
from PIL import Image, ImageFilter

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "../../paint"))

import painter
from scenes import MORNING, NIGHT

WIDTH, HEIGHT, SCALE = 640, 840, 2
EDGE, FLOOR = 100, 760
TARGET = os.path.join(os.path.dirname(os.path.abspath(__file__)), "branch.webp")


def along(points, count):
    steps = np.linspace(0, 1, count)
    corners = np.array(points, float)
    return [
        (1 - t) ** 3 * corners[0] + 3 * (1 - t) ** 2 * t * corners[1] + 3 * (1 - t) * t * t * corners[2] + t**3 * corners[3]
        for t in steps
    ]


def clusters(random, path, size, depth, spread=12):
    for index, (x, y) in enumerate(path):
        grow = size[0] + (size[1] - size[0]) * index / max(1, len(path) - 1)
        for _ in range(random.integers(1, 4)):
            wide = grow * random.uniform(0.45, 1.3)
            yield (x + random.normal(0, spread), y + random.normal(0, spread * 1.4), wide, wide * random.uniform(0.6, 0.95), depth + random.uniform(-0.08, 0.08))


def twig(context, palette, random, x, y, reach, lift):
    end = (x + reach, y + lift)
    painter.limb(context, palette, random, [(x, y), (x + reach * 0.3, y - 4), (x + reach * 0.7, y + lift * 0.4), end], 5, 1.5)
    path = [(x + reach * t, y + lift * t * t) for t in (0.55, 0.8, 1)]
    painter.blossoms(context, palette, random, list(clusters(random, path, (11, 8), 0.05, 5)), 1.2)


def hanging(context, palette, random, x, y, length):
    context.set_source_rgb(*painter.hexa(palette["bark"][1]))
    context.set_line_width(1.4)
    context.move_to(x, y)
    context.curve_to(x + 5, y + length * 0.4, x - 4, y + length * 0.7, x, y + length)
    context.stroke()
    for step in np.linspace(0.15, 1, 8):
        for _ in range(3):
            painter.flower(
                context,
                x + random.normal(0, 3.6 * (1.25 - step)),
                y + length * step + random.normal(0, 1.5),
                random.uniform(2.2, 3.6),
                random.uniform(0, 6),
                painter.ramp(palette["bloom"], random.uniform(0.45, 0.95)),
            )


def petal(context, size):
    context.move_to(0, 0)
    context.curve_to(-size * 0.62, -size * 0.3, -size * 0.5, -size * 1.02, -size * 0.12, -size)
    context.line_to(0, -size * 0.87)
    context.line_to(size * 0.12, -size)
    context.curve_to(size * 0.5, -size * 1.02, size * 0.62, -size * 0.3, 0, 0)


def sakura(context, random, x, y, size, light):
    tilt = random.uniform(0.68, 1)
    context.save()
    context.translate(x, y)
    context.rotate(random.uniform(0, math.tau))
    context.scale(1, tilt)
    for index in range(5):
        context.save()
        context.rotate(index * math.tau / 5 + random.normal(0, 0.06))
        petal(context, size)
        paint = cairo.RadialGradient(0, 0, 0, 0, 0, size)
        glow = light + random.uniform(-0.04, 0.04)
        paint.add_color_stop_rgb(0, 0.86 * glow, 0.32 * glow, 0.52 * glow)
        paint.add_color_stop_rgb(0.34, 0.98 * glow, 0.66 * glow, 0.78 * glow)
        paint.add_color_stop_rgb(1, glow, 0.91 * glow, 0.94 * glow)
        context.set_source(paint)
        context.fill_preserve()
        context.set_source_rgba(0.72, 0.28, 0.48, 0.35)
        context.set_line_width(0.5)
        context.stroke()
        context.restore()
    for _ in range(9):
        angle, reach = random.uniform(0, math.tau), size * random.uniform(0.2, 0.46)
        tip = (math.cos(angle) * reach, math.sin(angle) * reach)
        context.set_source_rgba(0.66, 0.16, 0.36, 0.8)
        context.set_line_width(0.5)
        context.move_to(0, 0)
        context.line_to(*tip)
        context.stroke()
        context.set_source_rgb(1, 0.83, 0.42)
        context.arc(*tip, size * 0.065, 0, math.tau)
        context.fill()
    context.restore()


def leaf(context, random, x, y, size, angle):
    context.save()
    context.translate(x, y)
    context.rotate(angle)
    paint = cairo.LinearGradient(0, -size * 0.3, 0, size * 0.3)
    paint.add_color_stop_rgb(0, 0.76, 0.5, 0.34)
    paint.add_color_stop_rgb(0.5, 0.55, 0.55, 0.28)
    paint.add_color_stop_rgb(1, 0.3, 0.4, 0.26)
    context.move_to(0, 0)
    context.curve_to(size * 0.3, -size * 0.42, size * 0.75, -size * 0.28, size, 0)
    context.curve_to(size * 0.7, size * 0.3, size * 0.3, size * 0.32, 0, 0)
    context.set_source(paint)
    context.fill()
    context.set_source_rgba(0.95, 0.82, 0.6, 0.5)
    context.set_line_width(0.6)
    context.move_to(0, 0)
    context.line_to(size * 0.9, 0)
    context.stroke()
    context.restore()


def adorn(context, random, path, spread, size, count):
    for _ in range(count):
        x, y = path[random.integers(len(path))]
        leaf(context, random, x + random.normal(0, spread), y + random.normal(0, spread), random.uniform(10, 17), random.uniform(0, math.tau))
    for _ in range(count * 3):
        x, y = path[random.integers(len(path))]
        sakura(context, random, x + random.normal(0, spread), y + random.normal(0, spread), random.uniform(*size), random.uniform(0.88, 1))


def fallen(context, random):
    for _ in range(80):
        x = EDGE + 180 + random.gamma(2, 80)
        if x > WIDTH - 12:
            continue
        fade = max(0.0, 1 - (x - EDGE) / (WIDTH - EDGE))
        y = FLOOR + random.normal(1, 3 + 9 * fade) + abs(random.normal(0, 8 * fade))
        size = random.uniform(3.6, 6.4)
        context.save()
        context.translate(x, y)
        context.rotate(random.uniform(0, math.tau))
        context.scale(1, random.uniform(0.5, 0.95))
        petal(context, size)
        context.set_source_rgb(*random.choice([(0.91, 0.55, 0.7), (1, 0.74, 0.84), (1, 0.9, 0.94)]))
        context.fill()
        context.restore()


def main():
    painter.W, painter.H, painter.K = WIDTH, HEIGHT, SCALE
    random = np.random.default_rng(21)
    palette = NIGHT | {"bloom": MORNING["bloom"], "bark": MORNING["bark"]}
    surface = cairo.ImageSurface(cairo.FORMAT_ARGB32, WIDTH * SCALE, HEIGHT * SCALE)
    context = cairo.Context(surface)
    context.scale(SCALE, SCALE)
    context.set_line_cap(cairo.LINE_CAP_ROUND)
    down = [(EDGE + 12, -30), (EDGE - 22, 230), (EDGE + 26, 480), (EDGE - 4, FLOOR - 60)]
    turn = [(EDGE - 6, FLOOR - 64), (EDGE - 10, FLOOR + 8), (EDGE + 60, FLOOR + 10), (EDGE + 170, FLOOR - 2)]
    away = [(EDGE + 160, FLOOR - 2), (EDGE + 220, FLOOR - 10), (EDGE + 290, FLOOR + 8), (EDGE + 370, FLOOR - 4)]
    back = list(clusters(random, along(down, 17), (12, 19), -0.22, 7)) + list(clusters(random, along(turn, 5), (22, 17), -0.22))
    painter.blossoms(context, palette, random, back)
    painter.limb(context, palette, random, down, 15, 12)
    painter.limb(context, palette, random, turn, 12, 8)
    painter.limb(context, palette, random, away, 8, 2)
    for x, y, reach, lift in ((EDGE + 4, 400, 62, -22), (EDGE + 130, FLOOR, 70, -34)):
        twig(context, palette, random, x, y, reach, lift)
    for x, y, reach in ((EDGE - 10, 560, 44), (EDGE + 96, FLOOR + 4, 34)):
        hanging(context, palette, random, x, y, reach)
    front = list(clusters(random, along(down, 12), (9, 15), 0.04, 8)) + list(clusters(random, along(turn, 5), (19, 14), 0.05, 10))
    front += list(clusters(random, along(away, 6)[1:], (11, 5), 0.03, 6))
    painter.blossoms(context, palette, random, front, 1.15)
    adorn(context, random, along(down, 30), 11, (6, 9.5), 12)
    adorn(context, random, along(turn, 14), 15, (7, 11.5), 8)
    adorn(context, random, along(away, 30)[:24], 6, (5, 8), 6)
    fallen(context, random)
    bloom = Image.fromarray(straight(painter.pixels(surface)), "RGBA")
    shade = Image.new("RGBA", bloom.size, (12, 6, 28, 0))
    shade.putalpha(bloom.getchannel("A").filter(ImageFilter.GaussianBlur(9 * SCALE)).point(lambda value: int(value * 0.5)))
    canvas = Image.new("RGBA", bloom.size)
    canvas.alpha_composite(shade, (6 * SCALE, 8 * SCALE), (0, 0, bloom.width - 6 * SCALE, bloom.height - 8 * SCALE))
    canvas.alpha_composite(bloom)
    canvas.resize((WIDTH * 9 // 8, HEIGHT * 9 // 8), Image.LANCZOS).save(TARGET, quality=80, method=6)


def straight(pixels):
    values = pixels.astype(float)
    alpha = np.maximum(values[..., 3:] / 255, 1e-3)
    return np.dstack([np.clip(values[..., :3] / alpha, 0, 255), values[..., 3]]).astype(np.uint8)


main()
