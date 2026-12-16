type Shim = Record<string, new (...parts: never[]) => unknown>;

type Engine = { shim: Shim; miri: WebAssembly.Module; libraries: Uint8Array[] };

type Result = { out: string; err: string; code: number };

type Wasi = {
  wasiImport: WebAssembly.ModuleImports;
  start: (instance: WebAssembly.Instance) => number;
};

type ThreadExports = { wasi_thread_start: (id: number, start: number) => void };

export const gunzipImpl = (bytes: ArrayBuffer) => async (): Promise<Uint8Array> => {
  const body = new Response(bytes).body;

  if (!body) {
    throw new Error("empty");
  }

  const plain = body.pipeThrough(new DecompressionStream("gzip"));
  return new Uint8Array(await new Response(plain).arrayBuffer());
};

export const engineImpl =
  (shimUrl: string) =>
  (miri: Uint8Array<ArrayBuffer>) =>
  (libraries: Uint8Array[]) =>
  async (): Promise<Engine> => ({
    shim: (await import(shimUrl)) as Shim,
    miri: await WebAssembly.compile(miri),
    libraries,
  });

const make = (shim: Shim, name: string, ...parts: unknown[]): unknown => {
  const Kind = shim[name] as unknown as new (...parts: unknown[]) => unknown;
  return new Kind(...parts);
};

export const executeImpl =
  (engine: Engine) =>
  (names: string[]) =>
  (args: string[]) =>
  (source: string) =>
  async (): Promise<Result> => {
    const { shim } = engine;
    const decoder = new TextDecoder();
    const outs: string[] = [];
    const errs: string[] = [];

    const sink = (into: string[]) =>
      make(shim, "ConsoleStdout", (bytes: Uint8Array) => into.push(decoder.decode(bytes)));
    const file = (bytes: Uint8Array) => make(shim, "File", bytes);
    const directory = (entries: [string, unknown][]) => make(shim, "Directory", entries);
    const preopen = (name: string, entries: [string, unknown][]) =>
      make(shim, "PreopenDirectory", name, new Map(entries));

    const libs = engine.libraries.map((bytes, index): [string, unknown] => [
      `${names[index]}.rlib`,
      file(bytes),
    ]);
    const target = directory([["lib", directory(libs)]]);
    const rustlib = directory([["x86_64-unknown-linux-gnu", target]]);
    const sysroot = preopen("/sysroot", [["lib", directory([["rustlib", rustlib]])]]);
    const root = preopen("/", [["main.rs", file(new TextEncoder().encode(source))]]);
    const input = make(shim, "OpenFile", file(new Uint8Array(0)));

    const wasi = make(
      shim,
      "WASI",
      args,
      [],
      [input, sink(outs), sink(errs), preopen("/tmp", []), sysroot, root],
    ) as Wasi;

    let running: WebAssembly.Instance | null = null;
    let threads = 1;

    const imports: WebAssembly.Imports = {
      env: { memory: new WebAssembly.Memory({ initial: 256, maximum: 4096, shared: false }) },
      wasi: {
        "thread-spawn": (start: number) => {
          threads += 1;
          const exports = running?.exports as ThreadExports | undefined;
          exports?.wasi_thread_start(threads - 1, start);
          return threads - 1;
        },
      },
      wasi_snapshot_preview1: wasi.wasiImport,
    };

    running = await WebAssembly.instantiate(engine.miri, imports);

    let code: number;

    try {
      code = wasi.start(running);
    } catch (problem) {
      code = (problem as { code?: number } | null)?.code ?? 1;
    }

    return { out: outs.join(""), err: errs.join(""), code };
  };
