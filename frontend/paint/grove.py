import json
import os

os.environ.update(PAINT_SCALE="2", PAINT_W="2400", PAINT_H="1000", PAINT_TREE="2.05")
from painter import *

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "../public/grove/")
ROOT = (1230, 760)

BACK = [
    (10, -292, 96, 40, -0.2), (104, -258, 86, 42, -0.2), (-80, -262, 76, 36, -0.18),
    (190, -212, 70, 36, -0.2), (30, -226, 90, 36, -0.28), (-150, -232, 50, 20, -0.2),
    (-236, -262, 48, 25, -0.12), (226, -244, 50, 30, -0.14), (6, -322, 74, 25, -0.06),
]
FRONT = [
    (140, -186, 68, 33, 0), (-16, -240, 88, 36, 0.04), (-158, -234, 50, 23, 0.03),
    (-214, -228, 40, 18, 0.05), (-262, -214, 27, 13, 0.06), (74, -208, 70, 34, 0.05),
    (-92, -200, 52, 24, 0.04), (-30, -180, 42, 18, 0.0), (40, -274, 80, 34, 0.1),
    (-70, -272, 60, 27, 0.1), (164, -256, 58, 30, 0.06),
]


def place(x, y):
    return ROOT[0] + x * T, ROOT[1] + y * T


def save(canvas, name, width):
    picture = Image.fromarray(straight(canvas), "RGBA")
    picture = picture.crop(picture.getbbox())
    picture = picture.resize((width, round(picture.height * width / picture.width)), Image.LANCZOS)
    picture.save(OUT + name, quality=84, method=6)
    print(name, picture.size)


def moon():
    rng = np.random.default_rng(6)
    canvas, context = surface()
    radius = 480
    context.arc(W / 2, H / 2, radius, 0, 7)
    context.clip()
    context.set_source_rgb(*hexa("#f0d3a6"))
    context.paint()
    shade = noise(rng, W, H, 260, 200, 4)
    for _ in range(15000):
        x, y = W / 2 + rng.uniform(-radius, radius), H / 2 + rng.uniform(-radius, radius)
        light = 0.7 - (x - W / 2) / 2600 - (y - H / 2) / 1250 + (shade[int(y), int(x)] - 0.5) * 0.8 + rng.normal(0, 0.05)
        context.set_source_rgba(*ramp(["#d9ad83", "#ecc898", "#f7dfb2", "#fff2d2"], light), 0.5)
        context.set_line_width(rng.uniform(5, 13))
        length, tilt = rng.uniform(14, 44), rng.normal(-0.25, 0.2)
        context.move_to(x, y)
        context.line_to(x + math.cos(tilt) * length, y + math.sin(tilt) * length)
        context.stroke()
    for dx, dy, size in ((-385, -40, 44), (392, -70, 38), (330, 60, 80), (-330, 60, 50), (60, -60, 36), (-60, 190, 92), (190, 250, 48)):
        x, y = W / 2 + dx, H / 2 + dy
        for _ in range(int(size * 5)):
            turn, reach = rng.uniform(0, 6.3), size * rng.uniform(0, 1) ** 0.5
            px, py = x + math.cos(turn) * reach, y + math.sin(turn) * reach * 0.9
            context.set_source_rgba(*ramp(["#c99a78", "#e0b98c"], 0.45 + math.sin(turn) * reach / size * 0.45 + rng.normal(0, 0.1)), 0.24)
            context.set_line_width(rng.uniform(4, 9))
            context.move_to(px - 9, py + 2)
            context.line_to(px + 9, py - 2)
            context.stroke()
    save(canvas, "moon.webp", 900)


def island():
    rng = np.random.default_rng(12)
    canvas, context = surface()
    middle, top, wide, tall = 1200, 290, 1080, 200
    xs = np.arange(middle - wide, middle + wide + 1, 6)
    share = (xs - middle) / wide
    rough = noise(rng, len(xs), 2, 46, 2, 4)[0]
    rim = top + tall * np.sqrt(np.clip(1 - share**2, 0, 1))
    deep = rim + np.clip(1 - np.abs(share) ** 1.7, 0, 1) * (150 + 430 * rough)
    context.move_to(xs[0], top)
    for x, y in zip(xs, deep):
        context.line_to(x, y)
    context.line_to(xs[-1], top)
    context.close_path()
    context.set_source_rgb(*hexa("#3a2644"))
    context.fill_preserve()
    context.save()
    context.clip()
    soil = ["#231630", "#3b2745", "#573a55", "#735065", "#916a76"]
    patch = noise(rng, W, H, 120, 70, 4)
    for _ in range(26000):
        x = rng.uniform(middle - wide, middle + wide)
        at = int((x - xs[0]) / 6)
        y = rng.uniform(rim[at] - 10, deep[at] + 10)
        fall = (y - rim[at]) / max(deep[at] - rim[at], 1)
        light = 0.72 - fall * 0.62 + (x - middle) / wide * 0.16 + (patch[min(int(y), H - 1), int(x)] - 0.5) * 1.2 + rng.normal(0, 0.06)
        context.set_source_rgba(*ramp(soil, light), 0.7)
        context.set_line_width(rng.uniform(3, 9))
        tilt = rng.normal(1.45 + (x - middle) / wide * 0.5, 0.25)
        length = rng.uniform(10, 34)
        context.move_to(x, y)
        context.line_to(x + math.cos(tilt) * length, y + math.sin(tilt) * length)
        context.stroke()
    context.restore()
    context.save()
    context.translate(middle, top)
    context.scale(wide, tall)
    context.arc(0, 0, 1, 0, 7)
    context.restore()
    context.set_source_rgb(*hexa(NIGHT["grass"][1]))
    context.fill()
    patch = noise(rng, W, H, 130, 40, 3)
    amount = 34000
    turn, reach = rng.uniform(0, 6.2832, amount), rng.random(amount) ** 0.5
    edge = rng.uniform(0, 6.2832, 5000)
    turn, reach = np.concatenate([turn, edge]), np.concatenate([reach, np.full(5000, 1.0)])
    x, y = middle + np.cos(turn) * reach * wide, top + np.sin(turn) * reach * tall
    for i in np.argsort(y):
        depth = (y[i] - top) / tall
        height = (15 + 9 * depth) * rng.uniform(0.6, 1.3)
        light = 0.56 - 0.08 * depth + (patch[int(y[i]), int(x[i])] - 0.5) * 1.25 + rng.normal(0, 0.09)
        lean = rng.normal(0.12, 0.35) * height
        root = y[i] + (rng.uniform(0, 26) if reach[i] == 1 and depth > -0.2 else 2)
        context.set_source_rgba(*ramp(NIGHT["grass"], light), 0.95)
        context.set_line_width(1.5 + 0.8 * depth)
        context.move_to(x[i], root)
        context.curve_to(x[i], root - height * 0.4, x[i] + lean * 0.4, root - height * 0.8, x[i] + lean, root - height)
        context.stroke()
    for _ in range(1300):
        turn, reach = rng.uniform(0, 6.3), rng.random() ** 0.6 * 0.86
        flower(context, middle + math.cos(turn) * reach * wide, top + math.sin(turn) * reach * tall, rng.uniform(2, 4.2), rng.uniform(0, 6), ramp(NIGHT["bloom"], rng.uniform(0.3, 0.9)))
    save(canvas, "island.webp", 1500)


def twigs(context, rng, start, angle, length, width, depth):
    end = (start[0] + math.cos(angle) * length, start[1] + math.sin(angle) * length)
    bend = rng.normal(0, length * 0.16)
    middle = ((start[0] + end[0]) / 2 + math.sin(angle) * bend, (start[1] + end[1]) / 2 - math.cos(angle) * bend)
    limb(context, NIGHT, rng, [start, middle, middle, end], width, width * 0.45)
    if depth:
        for side in (-1, 1):
            twigs(context, rng, end, angle + side * rng.uniform(0.25, 0.62), length * rng.uniform(0.62, 0.82), width * 0.5, depth - 1)


def bones():
    rng = np.random.default_rng(8)
    canvas, context = surface()
    s = T
    shade = cairo.RadialGradient(0, 0, 10, 0, 0, 260)
    shade.add_color_stop_rgba(0, *hexa("#0c0926"), 0.7)
    shade.add_color_stop_rgba(1, *hexa("#0c0926"), 0)
    context.save()
    context.translate(ROOT[0], ROOT[1] + 12)
    context.scale(1, 0.14)
    context.set_source(shade)
    context.arc(0, 0, 260, 0, 7)
    context.fill()
    context.restore()
    for x, y, angle, length, width in (
        (112, -198, -1.0, 46, 8), (150, -188, -0.35, 44, 6), (86, -158, -1.35, 50, 7), (200, -206, -0.2, 26, 3.4), (200, -206, -0.9, 34, 3.4),
        (-172, -213, -2.5, 40, 6), (-100, -176, -1.75, 52, 7), (-60, -150, -1.35, 60, 8), (-206, -222, -2.2, 28, 3.4), (-300, -200, 2.9, 12, 1.6),
        (6, -238, -1.95, 38, 6), (6, -238, -1.1, 40, 6), (8, -190, -0.75, 46, 5), (10, -150, -2.2, 44, 5),
    ):
        twigs(context, rng, place(x, y), angle, length * s, width * s, 4)
    at = lambda *points: [place(*point) for point in points]
    limb(context, NIGHT, rng, at((88, -150), (120, -178), (150, -188), (200, -206)), 13 * s, 4 * s)
    limb(context, NIGHT, rng, at((-164, -211), (-206, -224), (-246, -222), (-300, -200)), 9 * s, 2 * s)
    limb(context, NIGHT, rng, at((22, 12), (-2, -70), (64, -110), (112, -200)), 46 * s, 5 * s)
    limb(context, NIGHT, rng, at((-8, 12), (2, -96), (-62, -150), (-172, -213)), 50 * s, 5 * s)
    limb(context, NIGHT, rng, at((8, 10), (4, -70), (22, -140), (6, -240)), 44 * s, 5 * s)
    for reach, width in ((-44, 16), (48, 18), (-16, 20), (26, 18)):
        limb(context, NIGHT, rng, at((reach * 0.3, -18), (reach * 0.5, -4), (reach * 0.8, 4), (reach * 1.35, 11)), width * s, 3 * s)
    for _ in range(1500):
        x = ROOT[0] + rng.normal(0, 90)
        y = ROOT[1] + 20 + abs(rng.normal(0, 13))
        height = rng.uniform(9, 24)
        lean = rng.normal(0.1, 0.3) * height
        context.set_source_rgba(*ramp(NIGHT["grass"], rng.uniform(0.2, 0.62)), 0.95)
        context.set_line_width(rng.uniform(0.9, 1.8))
        context.move_to(x, y)
        context.curve_to(x, y - height * 0.4, x + lean * 0.4, y - height * 0.8, x + lean, y - height)
        context.stroke()
    return Image.fromarray(straight(canvas), "RGBA")


def straight(canvas):
    raw = pixels(canvas).astype(float)
    alpha = raw[..., 3:] / 255
    color = np.where(alpha > 0, raw[..., :3] / np.maximum(alpha, 1e-3), 0)
    return np.dstack([np.clip(color, 0, 255), raw[..., 3]]).astype("u1")


def tuft(pad, seed):
    rng = np.random.default_rng(seed)
    canvas, context = surface()
    x, y, wide, tall, depth = pad
    center = place(x, y)
    blossoms(context, NIGHT, rng, [(*center, wide * T, tall * T, depth)], 0.8)
    return Image.fromarray(straight(canvas), "RGBA")


def main():
    os.makedirs(OUT, exist_ok=True)
    tree = bones()
    tufts = [tuft(pad, 20 + index) for index, pad in enumerate(BACK + FRONT)]
    left = min(picture.getbbox()[0] for picture in [tree, *tufts])
    top = min(picture.getbbox()[1] for picture in [tree, *tufts])
    right = max(picture.getbbox()[2] for picture in [tree, *tufts])
    bottom = tree.getbbox()[3]
    wide, tall = right - left, bottom - top
    share = 1300 / wide
    print("frame", round(1300), round(tall * share), "root", round((ROOT[0] * K - left) / wide * 100, 2), round((ROOT[1] * K - top) / tall * 100, 2))
    tree.crop((left, top, right, bottom)).resize((1300, round(tall * share)), Image.LANCZOS).save(OUT + "tree.webp", quality=84, method=6)
    places = []
    for index, picture in enumerate(tufts):
        box = picture.getbbox()
        size = (round((box[2] - box[0]) * share), round((box[3] - box[1]) * share))
        picture.crop(box).resize(size, Image.LANCZOS).save(OUT + f"tuft-{index}.webp", quality=76, method=6)
        places.append([round((box[0] - left) / wide * 100, 2), round((box[1] - top) / tall * 100, 2), round((box[2] - box[0]) / wide * 100, 2)])
    print(json.dumps(places))


if __name__ == "__main__":
    os.makedirs(OUT, exist_ok=True)
    moon()
    island()
    main()
