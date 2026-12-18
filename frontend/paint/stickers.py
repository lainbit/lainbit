from friends import *

ART = os.path.join(os.path.dirname(os.path.abspath(__file__)), "../public/art/")
STICKERS = dict(
    go=("flame", "joy", (0.5, 0, 1, 1), (136, 176), 232),
    lost=("cards", "think", (0.5, 0, 1, 1), (142, 170), 230),
    done=("journal", "joy", (0.5, 0, 1, 1), (136, 160), 232),
    time=("alarm", "open", (0.5, 0, 1, 1), (146, 168), 234),
    sleepy=("sleep", "sleep", (0.62, 0, 1, 0.6), (130, 130), 120),
    thanks=("parcel", "joy", (0.48, 0, 1, 1), (150, 170), 234),
)


def prop(name, window):
    art = Image.open(f"{ART}{name}.webp").convert("RGBA")
    left, top, right, bottom = window
    piece = art.crop((round(left * art.width), round(top * art.height), round(right * art.width), round(bottom * art.height)))
    return piece.crop(piece.getbbox())


def main():
    folder = OUT + "stickers/"
    os.makedirs(folder, exist_ok=True)
    for tone, yarn in YARN.items():
        palette = DAYFUR | dict(light=(-0.6, -0.6, 0.5), scarf=yarn, book=yarn)
        faces = {}
        for name, (art, face, window, (wide, tall), floor) in STICKERS.items():
            if face not in faces:
                faces[face] = bear(palette, face, False).resize((300, 260), Image.LANCZOS)
            sheet = Image.new("RGBA", (420, 270))
            piece = prop(art, window)
            grow = min(wide / piece.width, tall / piece.height)
            piece = piece.resize((round(piece.width * grow), round(piece.height * grow)), Image.LANCZOS)
            sheet.alpha_composite(piece, (238, max(2, floor - piece.height)))
            sheet.alpha_composite(faces[face], (0, 8))
            sheet = sheet.crop((30, 0, 420, 270)).resize((338, 234), Image.LANCZOS)
            sheet.save(f"{folder}{tone}-{name}.webp", quality=84, method=6)


if __name__ == "__main__":
    main()
