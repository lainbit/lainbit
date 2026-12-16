type Value = number | string | Uint8Array | null;

type Statement = {
  getColumnNames: () => string[];
  step: () => boolean;
  get: () => Value[];
};

type Database = {
  iterateStatements: (source: string) => Iterable<Statement>;
  exec: (source: string) => { values: Value[][] }[];
  close: () => void;
};

type Engine = { Database: new () => Database };

declare function importScripts(...urls: string[]): void;
declare function initSqlJs(options: { locateFile: (file: string) => string }): Promise<Engine>;

export const initImpl = (base: string) => (): Promise<Engine> => {
  importScripts(base + "sql-wasm.js");
  return initSqlJs({ locateFile: (file) => base + file });
};

export const open = (engine: Engine) => (): Database => new engine.Database();

export const close = (database: Database) => (): void => database.close();

export const changes = (database: Database) => (): number =>
  Number(database.exec("select total_changes()")[0]?.values[0]?.[0] ?? 0);

export const eachStatement =
  (database: Database) =>
  (source: string) =>
  (each: (statement: Statement) => () => void) =>
  (): void => {
    for (const statement of database.iterateStatements(source)) {
      each(statement)();
    }
  };

export const columns = (statement: Statement) => (): string[] => statement.getColumnNames();

export const step = (statement: Statement) => (): boolean => statement.step();

const cellText = (value: Value): string => {
  if (value === null) {
    return "NULL";
  }

  if (value instanceof Uint8Array) {
    return `BLOB(${value.length})`;
  }

  return String(value);
};

export const rowTexts = (statement: Statement) => (): string[] => statement.get().map(cellText);
