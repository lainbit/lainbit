type System = {
  FS: {
    init: (
      input: () => null,
      output: (code: number | null) => void,
      error: (code: number | null) => void,
    ) => void;
  };
  _set_input_char: (code: number) => void;
};

type Setup = {
  base: string;
  script: string;
  assembly: string;
  onByte: (code: number) => () => void;
  onError: (text: string) => () => void;
  onBroken: () => void;
};

declare function importScripts(...urls: string[]): void;

const scope = self as unknown as { Module: System & Record<string, unknown> };

export const bootImpl = (setup: Setup) => (): void => {
  const output = (code: number | null) => {
    if (code !== null) {
      setup.onByte(code)();
    }
  };

  scope.Module = {
    arguments: [],
    locateFile: (file: string) => (file.includes(".wasm") ? setup.assembly : setup.base + file),
    preRun: [() => scope.Module.FS.init(() => null, output, output)],
    print: () => {},
    printErr: (text: string) => setup.onError(text)(),
    onAbort: () => setup.onBroken(),
  } as unknown as System & Record<string, unknown>;

  try {
    importScripts(setup.script);
  } catch {
    setup.onBroken();
  }
};

export const typeByte = (code: number) => (): void => scope.Module._set_input_char(code);
