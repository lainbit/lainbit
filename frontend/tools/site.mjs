import { cp, readFile, rm, writeFile } from "node:fs/promises";

const [source, target] = ["public", "site"].map((name) => new URL(`../${name}/`, import.meta.url));

await rm(target, { recursive: true, force: true });
await cp(source, target, { recursive: true });
const page = await readFile(new URL("index.html", target), "utf8");
await writeFile(new URL("index.html", target), page.replace("<title>", '<meta name="storage" content="device" />\n    <title>'));
