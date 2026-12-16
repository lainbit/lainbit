type Scope = { destroy: () => void };

type Tools = { get: (name: string) => unknown };

type Pyodide = {
  setStdout: (options: { batched: (text: string) => void }) => void;
  setStderr: (options: { batched: (text: string) => void }) => void;
  setStdin: (options: { stdin: () => null }) => void;
  globals: { get: (name: string) => () => Tools };
  runPython: (source: string, options: { globals: Tools }) => void;
};

type Engine = {
  newScope: () => Scope;
  runCell: (source: string, scope: Scope, name: string) => string;
};

export const loadImpl =
  (base: string) =>
  (helper: string) =>
  (printer: (kind: string) => (text: string) => () => void) =>
  async (): Promise<Engine> => {
    const loaded: { loadPyodide: (options: { indexURL: string }) => Promise<Pyodide> } =
      await import(base + "pyodide.mjs");
    const pyodide = await loaded.loadPyodide({ indexURL: base });

    pyodide.setStdout({ batched: (text) => printer("out")(text)() });
    pyodide.setStderr({ batched: (text) => printer("err")(text)() });
    pyodide.setStdin({ stdin: () => null });

    const tools = pyodide.globals.get("dict")();
    pyodide.runPython(helper, { globals: tools });

    return {
      newScope: tools.get("new_scope") as Engine["newScope"],
      runCell: tools.get("run_cell") as Engine["runCell"],
    };
  };

export const newScope = (engine: Engine) => (): Scope => engine.newScope();

export const runCell =
  (engine: Engine) => (scope: Scope) => (source: string) => (name: string) => (): string =>
    engine.runCell(source, scope, name);

export const destroy = (scope: Scope) => (): void => scope.destroy();
