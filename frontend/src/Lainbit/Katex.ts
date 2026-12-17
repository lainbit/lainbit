type Katex = (typeof import("katex"))["default"];

let katex: Katex | null = null;
let loading: Promise<void> | null = null;

const sheet = (): Promise<void> =>
  new Promise((done) => {
    const link = document.createElement("link");
    link.rel = "stylesheet";
    link.href = "katex/katex.min.css";
    link.onload = () => done();
    link.onerror = () => done();
    document.head.appendChild(link);
  });

export const isReady = (): boolean => katex !== null;

export const load = (): Promise<void> => {
  loading ??= Promise.all([import("katex"), sheet()]).then(([found]) => {
    katex = found.default;
  });
  return loading;
};

export const renderImpl =
  (displayMode: boolean) =>
  (source: string): string =>
    katex === null ? "" : katex.renderToString(source, { displayMode, throwOnError: false });
