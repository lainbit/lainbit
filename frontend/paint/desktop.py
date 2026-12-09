from pathlib import Path

from PIL import Image, ImageOps

PUBLIC = Path(__file__).resolve().parent.parent / "public"
ASSETS = Path(__file__).resolve().parent.parent.parent / "desktop" / "assets"
TONES = ["blue", "coral", "green", "lime", "orange", "pink", "purple", "sand", "yellow"]
SKIES = ["morning", "evening", "night"]


def fitted(source, height):
    width = round(source.width * height / source.height)
    return source.resize((width, height), Image.Resampling.LANCZOS)


def main():
    ASSETS.mkdir(parents=True, exist_ok=True)

    for path in sorted((PUBLIC / "art").glob("*.webp")):
        art = Image.open(path).convert("RGBA")
        fitted(art, min(art.height, 360)).save(ASSETS / f"art-{path.stem}.png", optimize=True)

    for path in sorted((PUBLIC / "scenery").glob("*-friend.webp")):
        Image.open(path).convert("RGBA").save(ASSETS / f"{path.stem}.png", optimize=True)

    for name in TONES + SKIES:
        land = Image.open(PUBLIC / "scenery" / f"{name}.webp").convert("RGB")
        fitted(land, 420).save(ASSETS / f"land-{name}.jpg", quality=90)

    for name in TONES:
        thumb = Image.open(PUBLIC / "scenery" / f"{name}-thumb.webp").convert("RGB")
        thumb.save(ASSETS / f"thumb-{name}.jpg", quality=90)

    edge = Image.open(PUBLIC / "scenery" / "edge.webp").convert("RGBA")
    torn = Image.new("RGBA", edge.size, (255, 255, 255, 0))
    torn.putalpha(ImageOps.invert(edge.getchannel("A")))
    fitted(torn, 96).save(ASSETS / "edge.png", optimize=True)


main()
