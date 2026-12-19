import sys
from pathlib import Path

here = Path(__file__).resolve().parent
sys.path.insert(0, str(here))

import props
from PIL import Image

props.put_bear = lambda *arguments: None

names = {
    "alarm": "clock",
    "flame": "flame",
    "cards": "cards",
    "journal": "calendar",
    "Writing": "pencil",
    "Chemistry": "flask",
    "Biology": "plant",
    "Geography": "globe",
}

tracks = [
    "Writing",
    "Portuguese",
    "SchoolMath",
    "Physics",
    "Chemistry",
    "Biology",
    "History",
    "Geography",
    "Society",
    "Foundations",
    "Mathematics",
    "Interfaces",
    "Algorithms",
    "Systems",
    "Networks",
    "Databases",
    "Software",
    "Intelligence",
    "Languages",
    "Theory",
    "Functional",
    "Career",
    "CivilService",
    "Core",
    "Courts",
    "Police",
    "Revenue",
    "Banking",
    "SocialSecurity",
    "Education",
]

symbols = {symbol.get("id"): symbol for symbol in props.root.iter(props.NS + "symbol")}
target = here.parent / "public" / "props"
target.mkdir(exist_ok=True)

for source, name in list(names.items()) + [(track, track) for track in tracks]:
    image = props.paint(symbols[source])
    image = image.crop(image.getchannel("A").point(lambda value: 255 if value > 24 else 0).getbbox())
    image.thumbnail((300, 300), Image.LANCZOS)
    image.save(target / f"{name}.webp", quality=88, method=6)
    print(name, image.size)
