import { execFileSync } from "node:child_process";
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

const english =
  "A free study notebook for computer science: block notes, a path of whole courses, and spaced review.";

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

const styles = (): Promise<unknown> =>
  esbuild.build({
    entryPoints: ["src/Main.css"],
    bundle: true,
    minify: true,
    target: ["chrome100", "firefox100", "safari15"],
    external: ["*.webp", "*.svg"],
    outfile: "public/style.css",
  });

const ffi = async (): Promise<void> => {
  const sources = globSync("src/**/*.ts");
  run("oxfmt", ...sources);
  run("tsrs", "-p", "tsconfig.json");
  await esbuild.build({
    entryPoints: sources.filter((file) => !file.endsWith(".d.ts")),
    outdir: "src",
    outbase: "src",
    format: "esm",
    logLevel: "warning",
  });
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

const site = (): void => {
  rmSync("site", { recursive: true, force: true });
  copy("public", "site");
  const page = readFileSync("public/index.html", "utf8").replace(
    "<title>",
    '<meta name="storage" content="device" /><title>',
  );
  writeFileSync("site/index.html", page);
  writeFileSync(
    "site/index.en.html",
    page
      .replace('lang="pt-BR"', 'lang="en"')
      .replace("manifest.json", "manifest.en.json")
      .replace(/name="description" content="[^"]*"/, `name="description" content="${english}"`),
  );
};

const build = async (): Promise<void> => {
  assets();
  await styles();
  await ffi();
  await app();
  await Promise.all(workers.map(worker));
};

await build();

if (process.argv.includes("site")) {
  site();
}
