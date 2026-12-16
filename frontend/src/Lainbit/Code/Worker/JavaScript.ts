type Entry = { key: string; value: unknown };

type Pair = { key: unknown; value: unknown };

type Printer = (kind: string) => (parts: unknown[]) => () => void;

type Effectful<T> = (value: T) => () => void;

const isObject = (value: unknown): value is object =>
  (typeof value === "object" && value !== null) || typeof value === "function";

export const asText = (value: unknown): string => String(value);

export const jsonText = (value: unknown): string => JSON.stringify(value) ?? "undefined";

export const functionName = (value: unknown): string =>
  typeof value === "function" ? value.name : "";

export const listed = (value: unknown): unknown[] =>
  Array.from(value as Iterable<unknown> | ArrayLike<unknown>);

export const pairs = (value: unknown): Pair[] =>
  Array.from(value as Map<unknown, unknown>, ([key, item]) => ({ key, value: item }));

export const sizeOf = (value: unknown): number => (value as { size: number }).size;

export const isoDate = (value: unknown): string | null => {
  try {
    return (value as Date).toISOString();
  } catch {
    return null;
  }
};

export const constructorName = (value: unknown): string | null => {
  if (!isObject(value)) {
    return null;
  }

  const maker = (value as { constructor?: unknown }).constructor;
  return typeof maker === "function" && maker !== Object ? maker.name : null;
};

export const entries = (value: unknown): Entry[] =>
  isObject(value) ? Object.entries(value).map(([key, item]) => ({ key, value: item })) : [];

export const keys = (value: unknown): string[] => (isObject(value) ? Object.keys(value) : []);

export const memberImpl =
  (name: string) =>
  (value: unknown): unknown =>
    isObject(value) ? ((value as Record<string, unknown>)[name] ?? null) : null;

export const hookConsole = (printer: Printer) => (table: Effectful<unknown>) => (): void => {
  const print =
    (kind: string) =>
    (...parts: unknown[]) =>
      printer(kind)(parts)();

  console.log = print("out");
  console.info = print("out");
  console.debug = print("out");
  console.warn = print("warn");
  console.error = print("err");
  console.table = (data: unknown) => table(data)();
};

export const onFailures = (report: Effectful<unknown>) => (): void => {
  self.addEventListener("error", (event) => {
    event.preventDefault();
    report(event.error ?? { name: "Error", message: event.message ?? "" })();
  });

  self.addEventListener("unhandledrejection", (event) => {
    event.preventDefault();
    report(event.reason)();
  });
};

export const sucraseImpl = (url: string) => async (): Promise<(source: string) => () => string> => {
  const loaded: {
    transform: (
      source: string,
      options: { transforms: string[]; disableESTransforms: boolean },
    ) => { code: string };
  } = await import(url);

  return (source) => () =>
    loaded.transform(source, { transforms: ["typescript"], disableESTransforms: true }).code;
};
