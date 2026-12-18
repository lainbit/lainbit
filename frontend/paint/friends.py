from painter import *
from scenes import DAYFUR
OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "../public/friends/")

YARN = dict(
    blue=["#1f4c8a", "#3f7fcb", "#78b6f5", "#c2e1ff"],
    yellow=["#9a5f12", "#dd9a22", "#ffcb48", "#ffe9a3"],
    purple=["#49318f", "#7757cf", "#ac91ff", "#ddd0ff"],
    coral=["#95301f", "#d9533a", "#ff8468", "#ffc4b3"],
    green=["#1b6a50", "#36a27c", "#74d6ac", "#c4f5de"],
    orange=["#954312", "#da7324", "#ffa04a", "#ffd5a6"],
)


def main():
    os.makedirs(OUT, exist_ok=True)
    for name, yarn in YARN.items():
        palette = DAYFUR | dict(light=(-0.6, -0.6, 0.5), scarf=yarn, book=yarn)
        for mood, face, book in (("study", "open", True), ("rest", "joy", False)):
            picture = bear(palette, face, book).resize((300, 260), Image.LANCZOS)
            picture.save(f"{OUT}{name}-{mood}.webp", quality=86, method=6)
            if not book:
                picture.crop((66, 20, 234, 164)).save(f"{OUT}{name}-head.webp", quality=86, method=6)


if __name__ == "__main__":
    main()
