import json
import re
from pathlib import Path

FRONTEND = Path(__file__).resolve().parent.parent
CORE = FRONTEND.parent / "core/src/Lainbit"
STRING = r'"(?:[^"\\]|\\.)*"'


def strings(source):
    return [json.loads(text) for text in re.findall(STRING, source)]


def field(source, name, after):
    return re.search(rf"\b{name} =(.*?)\n\s+{after}", source, re.S)[1]


def read_essentials(source):
    return strings(re.search(r"^essentials =\n(.*?)\n  \]", source, re.S | re.M)[1])


def topics(source, lessons, parts, steps):
    for chunk in re.split(r"[\[,] Topic\n", source)[1:]:
        resources = strings(field(chunk, "resources", ", project ="))
        slug = strings(field(chunk, "slug", ", title ="))[0]
        yield {
            "slug": slug,
            "title": strings(field(chunk, "title", ", track ="))[0],
            "track": field(chunk, "track", ", prereqs =").strip(),
            "prereqs": strings(field(chunk, "prereqs", ", summary =")),
            "summary": strings(field(chunk, "summary", ", goals ="))[0],
            "goals": [goal for part in parts.get(slug, []) for goal in part["goals"]] + strings(field(chunk, "goals", ", resources =")),
            "parts": parts.get(slug, []),
            "resources": [{"title": title, "url": url} for title, url in zip(resources[::2], resources[1::2])],
            "lessons": lessons.get(slug, []),
            "project": strings(field(chunk, "project", "}"))[0],
            **({"step": steps.index(slug) + 1} if slug in steps else {}),
        }


def read_lessons(source):
    found = {}
    for slug, body in re.findall(rf"[\[,] \( ({STRING})\n(.*?)\n      \)", source, re.S):
        found[json.loads(slug)] = [
            {"teacher": json.loads(teacher), "title": json.loads(title), "url": json.loads(url), "minutes": int(minutes)}
            for teacher, title, url, minutes in re.findall(rf"Lesson ({STRING}) ({STRING}) ({STRING}) (\d+)", body)
        ]
    return found


def read_parts(source):
    found = {}
    for slug, body in re.findall(rf"[\[,] \( ({STRING})\n(.*?)\n      \)", source, re.S):
        found[json.loads(slug)] = [
            {"name": json.loads(name), "goals": strings(goals), "lessons": strings(lessons)}
            for name, goals, lessons in re.findall(rf"Part ({STRING}) \[(.*?)\] \[(.*?)\]\n", body)
        ]
    return found


def tracks(source):
    names = re.findall(r"^  [=|] (\w+)$", re.search(r"^data Track\n(.*?)  deriving", source, re.S | re.M)[1], re.M)
    labels = dict(re.findall(r'^  (\w+) -> "(.*?)"$', re.search(r"^trackName = (.*?)\n\n", source, re.S | re.M)[1], re.M))
    first = names.index("Writing")
    return [{"track": name, "name": labels[name], "course": "Computing" if index < first else "Enem"} for index, name in enumerate(names)]


def main():
    read = lambda name: (CORE / f"{name}.hs").read_text()
    lessons = read_lessons(read("Lessons"))
    parts = read_parts(read("Parts"))
    steps = read_essentials(read("Curriculum"))
    roadmap = {
        "topics": [topic for name in ("Curriculum", "Enem") for topic in topics(read(name), lessons, parts, steps)],
        "tracks": tracks(read("Roadmap")),
    }
    (FRONTEND / "public/roadmap.json").write_text(json.dumps(roadmap, ensure_ascii=False, separators=(",", ":")))


main()
