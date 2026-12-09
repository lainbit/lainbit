import re
from pathlib import Path

import cairo

PUBLIC = Path(__file__).resolve().parent.parent / "public"
NIGHT, PINK = "#1c1726", "#ff74ab"
SIZE = 512

BLOSSOM = (
    "M159.7 134.5C140.3 110.6 123.9 59.7 216 14.1C226.8 20.3 245.1 36.8 256 44.2C266.9 36.8 285.2 20.3 296 14.1"
    "C388.1 59.7 350.4 139.4 331.3 163.5C348.2 137.7 412.4 77.3 484.2 150.8C481.5 163 471.6 185.6 467.9 198.2"
    "C478.3 206.2 499.6 218.6 508.9 227C494 328.6 406.6 317.4 377.8 306.5C407.4 314.7 484.7 357.1 437.1 448.1"
    "C424.6 449.4 400.1 446.9 386.9 447.3C382.5 459.7 377.4 483.8 372.3 495.2C271.1 512.4 254.5 441.1 256 410.4"
    "C257.5 441.1 240.9 512.4 139.7 495.2C134.6 483.8 129.5 459.7 125.1 447.3C111.9 446.9 87.4 449.4 74.9 448.1"
    "C27.3 357.1 104.6 314.7 134.2 306.5C105.4 317.4 18 328.6 3.1 227C12.4 218.6 33.7 206.2 44.1 198.2"
    "C40.4 185.6 30.4 163 27.8 150.8C99.6 77.3 143 108.6 159.7 134.5Z"
)
LAMBDA = (
    "M167.6 164.6C196 141.5 235.2 152.4 255.5 193C278.5 240.3 302.8 294.4 336.6 347.1C361 384.9 382.6 406.5 428.6 411.9"
    "C405.5 435 363.7 439 335.3 414.7C305.6 389 289.3 352.4 271.8 313.3C255.5 356.5 231.2 393 200.1 420"
    "C177.1 440.3 150.1 444.4 120.3 440.3C158.2 416 213.6 363.3 248.7 274.1C238 248.4 227.1 217.2 212.3 198.4"
    "C200.1 182.1 185.2 171.3 167.6 164.6Z"
)


def svg():
    mark = f'<path fill="{PINK}" fill-rule="evenodd" d="{BLOSSOM}{LAMBDA}"/>'
    return f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {SIZE} {SIZE}">{mark}</svg>\n'


def trace(context, path):
    for kind, body in re.findall(r"([MLCZ])([^MLCZ]*)", path):
        points = [float(number) for number in body.split()]
        {"M": context.move_to, "L": context.line_to, "C": context.curve_to, "Z": context.close_path}[kind](*points)


def ink(context, color):
    context.set_source_rgb(*(int(color[at : at + 2], 16) / 255 for at in (1, 3, 5)))


def png(name, size, ground=None, share=1):
    surface = cairo.ImageSurface(cairo.FORMAT_ARGB32, size, size)
    context = cairo.Context(surface)
    if ground:
        ink(context, ground)
        context.paint()
    context.translate(size * (1 - share) / 2, size * (1 - share) / 2)
    context.scale(size * share / SIZE, size * share / SIZE)
    context.set_fill_rule(cairo.FILL_RULE_EVEN_ODD)
    trace(context, BLOSSOM + LAMBDA)
    ink(context, PINK)
    context.fill()
    surface.write_to_png(str(PUBLIC / name))


(PUBLIC / "logo.svg").write_text(svg())
png("favicon.png", 64)
png("icon-192.png", 192)
png("icon-512.png", 512)
png("touch-icon.png", 180, NIGHT, 0.76)
