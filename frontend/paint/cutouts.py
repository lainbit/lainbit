from pathlib import Path

from PIL import Image

root = Path(__file__).resolve().parent.parent / "public"
names = {
    "alarm": ("clock", 0.45),
    "flame": ("flame", 0.5),
    "cards": ("cards", 0.5),
    "journal": ("calendar", 0.5),
    "Writing": ("pencil", 0.52),
    "Chemistry": ("flask", 0.52),
    "Biology": ("plant", 0.5),
    "Geography": ("globe", 0.5),
}

tracks = {
    "Writing": 0.52,
    "Portuguese": ("sheet", (0.55, 0, 1, 1)),
    "SchoolMath": 0.47,
    "Physics": 0.5,
    "Chemistry": 0.52,
    "Biology": 0.5,
    "History": 0.5,
    "Geography": 0.5,
    "Society": ("Society", (0.6, 0, 1, 0.5)),
    "Foundations": 0.5,
    "Mathematics": 0.5,
    "Interfaces": 0.5,
    "Algorithms": 0.5,
    "Systems": 0.5,
    "Networks": 0.5,
    "Databases": 0.5,
    "Software": 0.5,
    "Intelligence": 0.5,
    "Languages": 0.5,
    "Theory": ("Theory", (0.68, 0, 1, 1)),
    "Functional": 0.5,
    "Career": 0.5,
}

def boxed(start):
    return start if isinstance(start, tuple) else (start, 0, 1, 1)


jobs = [(source, name, (start, 0, 1, 1)) for source, (name, start) in names.items()] + [
    (value[0], track, value[1]) if isinstance(value, tuple) else (track, track, boxed(value)) for track, value in tracks.items()
]

target = root / "props"
target.mkdir(exist_ok=True)

for source, name, box in jobs:
    image = Image.open(root / "art" / f"{source}.webp").convert("RGBA")
    width, height = image.size
    piece = image.crop((int(width * box[0]), int(height * box[1]), int(width * box[2]), int(height * box[3])))
    alpha = piece.getchannel("A").point(lambda value: 255 if value > 90 else 0)
    columns = [x for x in range(piece.width) if alpha.crop((x, 0, x + 1, piece.height)).getbbox()]
    runs = []
    for x in columns:
        if runs and x == runs[-1][1] + 1:
            runs[-1][1] = x
        else:
            runs.append([x, x])
    left, right = max(runs, key=lambda run: run[1] - run[0])
    piece = piece.crop((left, 0, right + 1, piece.height))
    piece = piece.crop(piece.getchannel("A").point(lambda value: 255 if value > 20 else 0).getbbox())
    if name == "Society":
        corner = Image.new("RGBA", (int(piece.width * 0.22), int(piece.height * 0.3)))
        piece.paste(corner, (0, piece.height - corner.height))
        piece = piece.crop(piece.getbbox())
    piece.save(target / f"{name}.webp", quality=88, method=6)
    print(name, piece.size)
