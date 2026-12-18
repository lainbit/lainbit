import os
import sys
from fontTools.ttLib import TTFont
from PIL import Image, ImageDraw, ImageFont

ROOT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..")
PUBLIC = os.path.join(ROOT, "public")
OUT = os.path.join(PUBLIC, "social")
W, H = 1200, 630

CARDS = {
    "pt": dict(
        title="Estude de graça\npara o ENEM\ne concursos",
        lead="Mais de 100 mil questões com gabarito oficial",
    ),
    "en": dict(
        title="A computer science degree, at your own pace",
        lead="Complete free university courses, in order",
    ),
}


def font(family, weight, size, cache={}):
    if family not in cache:
        source = os.path.join(PUBLIC, "fonts", family, "files", family + "-latin-wght-normal.woff2")
        target = os.path.join("/tmp", family + ".ttf")
        face = TTFont(source)
        face.flavor = None
        face.save(target)
        cache[family] = target
    loaded = ImageFont.truetype(cache[family], size)
    loaded.set_variation_by_axes([weight])
    return loaded


def wrapped(draw, text, face, width):
    lines, line = [], ""
    for word in text.split():
        attempt = (line + " " + word).strip()
        if draw.textlength(attempt, font=face) <= width or not line:
            line = attempt
        else:
            lines.append(line)
            line = word
    return lines + [line]


def card(language, words):
    sky = Image.open(os.path.join(PUBLIC, "scenery", "night-tall.webp")).convert("RGB")
    scale = H / sky.height * 1.18
    sky = sky.resize((round(sky.width * scale), round(sky.height * scale)), Image.LANCZOS)
    left = round(sky.width * 0.07)
    image = sky.crop((left, sky.height - H, left + W, sky.height))
    friend = Image.open(os.path.join(PUBLIC, "scenery", "night-friend.webp")).convert("RGBA")
    friend = friend.resize((300, 265), Image.LANCZOS)
    image.paste(friend, (770, H - 270), friend)
    draw = ImageDraw.Draw(image)
    logo = Image.open(os.path.join(PUBLIC, "icon-512.png")).convert("RGBA").resize((58, 58), Image.LANCZOS)
    image.paste(logo, (72, 64), logo)
    draw.text((144, 70), "lainbit", font=font("gabarito", 700, 40), fill="#ffffff")
    title = font("gabarito", 700, 70)
    y = 170
    for line in [line for part in words["title"].split("\n") for line in wrapped(draw, part, title, 700)]:
        draw.text((72, y), line, font=title, fill="#ffffff")
        y += 76
    draw.text((72, y + 22), words["lead"], font=font("onest", 500, 30), fill="#ffffff")
    os.makedirs(OUT, exist_ok=True)
    image.save(os.path.join(OUT, language + ".jpg"), quality=88, optimize=True, progressive=True)


if __name__ == "__main__":
    for language in sys.argv[1:] or list(CARDS):
        card(language, CARDS[language])
