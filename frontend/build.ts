import { execFileSync } from "node:child_process";
import { dirname } from "node:path";
import { createHash } from "node:crypto";
import {
  cpSync,
  globSync,
  mkdirSync,
  readFileSync,
  readdirSync,
  realpathSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import * as esbuild from "esbuild";

const workers = ["JavaScript", "Python", "Sql", "Lua", "Haskell", "Rust"];

const run = (command: string, ...args: string[]): void => {
  execFileSync(command, args, { stdio: "inherit" });
};

const fresh = (folder: string): void => {
  rmSync(folder, { recursive: true, force: true });
  mkdirSync(folder, { recursive: true });
};

const copy = (from: string, to: string): void => {
  cpSync(realpathSync(from), to, { recursive: true });
};

const assets = (): void => {
  fresh("public/katex");
  copy("node_modules/katex/dist/katex.min.css", "public/katex/katex.min.css");
  copy("node_modules/katex/dist/fonts", "public/katex/fonts");
  fresh("public/fonts");
  for (const font of readdirSync("node_modules/@fontsource-variable")) {
    copy(`node_modules/@fontsource-variable/${font}`, `public/fonts/${font}`);
  }
};

const entrance = (): void => {
  const shelves = JSON.parse(text("public/questions/index.json")) as { file: string }[];
  const own = shelves.filter(({ file }) => file.startsWith("vestibular/"));
  writeFileSync("public/questions/vestibular.json", JSON.stringify(own));
};

const styles = (): Promise<unknown> =>
  esbuild.build({
    entryPoints: ["src/Main.css"],
    bundle: true,
    minify: true,
    target: ["chrome100", "firefox100", "safari15"],
    external: ["*.webp", "*.svg"],
    outfile: "public/style.css",
  });

const sources = (): string[] => globSync("src/**/*.ts");

const functions = (): string[] => globSync("api/*.ts");

const foreign = (): Promise<unknown> =>
  esbuild.build({
    entryPoints: sources().filter((file) => !file.endsWith(".d.ts")),
    outdir: "src",
    outbase: "src",
    format: "esm",
    logLevel: "warning",
  });

const ffi = async (): Promise<void> => {
  run("oxfmt", ...functions(), ...sources());
  run("tsrs", "-p", "tsconfig.json");
  await foreign();
};

const check = async (): Promise<void> => {
  run("oxfmt", "--check", "build.ts", ...functions(), ...sources());
  run("tsrs", "-p", "tsconfig.json");
  await foreign();
  run("spago", "build");
};

const app = (): Promise<unknown> => {
  run("spago", "build");
  rmSync("public/chunks", { recursive: true, force: true });
  return esbuild.build({
    stdin: {
      contents: `
        import { main } from "./output-es/Main/index.js";
        main({ exam: () => import("./output-es/Lainbit.View.Exam/index.js").then((found) => found.mkExam) })();
      `,
      resolveDir: ".",
      sourcefile: "app.js",
    },
    bundle: true,
    splitting: true,
    format: "esm",
    minify: true,
    platform: "browser",
    outdir: "public",
    entryNames: "app",
    chunkNames: "chunks/[name]-[hash]",
    logLevel: "warning",
  });
};

const worker = (name: string): Promise<unknown> =>
  esbuild.build({
    stdin: {
      contents: `import { main } from "./output-es/Lainbit.Code.Worker.${name}/index.js"; main();`,
      resolveDir: ".",
    },
    bundle: true,
    minify: true,
    format: "iife",
    platform: "browser",
    outfile: `public/workers/${name.toLowerCase()}.js`,
    logLevel: "warning",
  });

const shell = [
  "app.js",
  "style.css",
  "manifest.json",
  "manifest.en.json",
  "logo.svg",
  "favicon.png",
  "icon-192.png",
  "icon-512.png",
  "katex/katex.min.css",
  "roadmap.json",
  "roadmap.en.json",
  "questions/index.json",
  "questions/vestibular.json",
  "bear.svg",
  "box.svg",
  "box-done.svg",
];

const offline = (folder: string, home: string, page: string): Promise<unknown> => {
  const fonts = readdirSync(`${folder}/fonts`).map((font) => `fonts/${font}/index.css`);
  const chunks = readdirSync(`${folder}/chunks`).map((chunk) => `chunks/${chunk}`);
  const art = readdirSync(`${folder}/art`).map((picture) => `art/${picture}`);
  const styles = readFileSync(`${folder}/style.css`, "utf8");
  const props = [...new Set(styles.match(/props\/\w+\.webp/g))];
  const files = [home, ...shell, ...fonts, ...chunks, ...art, ...props];
  const hash = createHash("sha256");

  for (const file of [...shell, ...fonts, ...chunks, ...art, ...props, page]) {
    hash.update(readFileSync(`${folder}/${file}`));
  }

  return esbuild.build({
    entryPoints: ["src/Offline.ts"],
    bundle: true,
    minify: true,
    format: "iife",
    define: {
      LAINBIT_VERSION: JSON.stringify(hash.digest("hex").slice(0, 12)),
      LAINBIT_FILES: JSON.stringify(files),
      LAINBIT_HOME: JSON.stringify(home),
    },
    outfile: `${folder}/sw.js`,
    logLevel: "warning",
  });
};

type Landing = {
  pages: (sources: {
    roadmap: string;
    translated: string;
    questions: string;
    sisu: string;
  }) => () => { file: string; text: string }[];
};

const text = (file: string): string => readFileSync(file, "utf8");

const door = (): Promise<unknown> =>
  esbuild.build({
    stdin: {
      contents: `import { main } from "./output-es/Lainbit.Door/index.js"; main();`,
      resolveDir: ".",
    },
    bundle: true,
    minify: true,
    format: "iife",
    platform: "browser",
    outfile: "site/door.js",
    logLevel: "warning",
  });

const landing = async (): Promise<void> => {
  const landing = (await import("./output-es/Lainbit.Landing/index.js")) as Landing;

  const pages = landing.pages({
    roadmap: text("public/roadmap.json"),
    translated: text("public/roadmap.en.json"),
    questions: text("public/questions/index.json"),
    sisu: text("public/sisu/2026.json"),
  })();

  for (const { file, text } of pages) {
    mkdirSync(dirname(`site/${file}`), { recursive: true });
    writeFileSync(`site/${file}`, text);
  }

  await esbuild.build({
    entryPoints: ["src/Landing.css"],
    bundle: true,
    minify: true,
    target: ["chrome100", "firefox100", "safari15"],
    external: ["*.webp", "*.svg"],
    outfile: "site/landing.css",
  });
  await door();
  mkdirSync("site/shots", { recursive: true });
  for (const shot of globSync("../docs/*.webp")) {
    copy(shot, `site/shots/${shot.split("/").pop()}`);
  }
};

const site = async (): Promise<void> => {
  rmSync("site", { recursive: true, force: true });
  copy("public", "site");
  rmSync("site/index.html");
  writeFileSync(
    "site/app.html",
    readFileSync("public/index.html", "utf8").replace(
      "<title>",
      '<meta name="storage" content="device" /><meta name="robots" content="noindex" /><title>',
    ),
  );
  await landing();
  await offline("site", "app", "app.html");
};

const build = async (): Promise<void> => {
  assets();
  entrance();
  await styles();
  await ffi();
  await app();
  await Promise.all(workers.map(worker));
  await offline("public", "./", "index.html");
};

if (process.argv.includes("check")) {
  await check();
} else {
  await build();
  if (process.argv.includes("site")) {
    await site();
  }
}
