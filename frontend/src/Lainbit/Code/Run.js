const pyodideBase = "https://cdn.jsdelivr.net/pyodide/v314.0.8/full/";
const sqlBase = "https://cdn.jsdelivr.net/npm/sql.js@1.17.0/dist/";

const shared = `
const outputLimit = 20000;
const rowLimit = 200;
let cell = 0;
let items = [];
let size = 0;
let flushedAt = 0;
const flush = () => {
  flushedAt = Date.now();
  postMessage({ type: "output", cell, items: items.slice() });
};
const blank = { text: "", line: 0, columns: [], rows: [], total: 0, count: 0 };
const add = (item) => {
  if (size > outputLimit) return;
  const full = { ...blank, ...item };
  size += full.text.length + full.rows.length * 20;
  const last = items[items.length - 1];
  if (full.kind === "out" && last && last.kind === "out") last.text += full.text;
  else items.push(full);
  if (size > outputLimit) items.push({ ...blank, kind: "cut" });
  if (Date.now() - flushedAt > 120) flush();
};
const begin = (index) => {
  cell = index;
  items = [];
  size = 0;
  postMessage({ type: "start", cell });
};
const finish = () => {
  flush();
  postMessage({ type: "finish", cell });
};
const failed = () => items.some((item) => item.kind === "error");
`;

const javascriptWorker = `(() => {
${shared}
const show = (value, depth, seen) => {
  if (typeof value === "string") return depth ? JSON.stringify(value) : value;
  if (typeof value === "function") return "[Function " + (value.name || "anonymous") + "]";
  if (typeof value === "bigint") return value + "n";
  if (typeof value === "symbol") return value.toString();
  if (value === null || typeof value !== "object") return String(value);
  if (seen.has(value)) return "[Circular]";
  if (depth > 4) return Array.isArray(value) ? "[Array]" : "[Object]";
  seen.add(value);
  const inner = (part) => show(part, depth + 1, seen);
  const wrap = (open, parts, close) => parts.length ? open + " " + parts.join(", ") + " " + close : open + close;
  let text;
  if (Array.isArray(value)) text = wrap("[", value.map(inner), "]");
  else if (value instanceof Map) text = wrap("Map(" + value.size + ") {", [...value].map(([key, part]) => inner(key) + " => " + inner(part)), "}");
  else if (value instanceof Set) text = wrap("Set(" + value.size + ") {", [...value].map(inner), "}");
  else if (value instanceof Error) text = value.name + ": " + value.message;
  else if (value instanceof Date) text = value.toISOString();
  else if (value instanceof RegExp) text = String(value);
  else {
    const kind = value.constructor && value.constructor !== Object ? value.constructor.name + " " : "";
    const key = (name) => /^[A-Za-z_$][\\w$]*$/.test(name) ? name : JSON.stringify(name);
    text = kind + wrap("{", Object.entries(value).map(([name, part]) => key(name) + ": " + inner(part)), "}");
  }
  seen.delete(value);
  return text;
};
const line = (parts) => parts.map((part) => show(part, 0, new Set())).join(" ") + "\\n";
const cellText = (value) => value === undefined ? "" : typeof value === "string" ? value : show(value, 1, new Set());
console.log = console.info = console.debug = (...parts) => add({ kind: "out", text: line(parts) });
console.warn = (...parts) => add({ kind: "warn", text: line(parts) });
console.error = (...parts) => add({ kind: "err", text: line(parts) });
console.table = (data) => {
  if (!data || typeof data !== "object") return console.log(data);
  const entries = Object.entries(data);
  const columns = [];
  entries.forEach(([, row]) => {
    if (row && typeof row === "object") Object.keys(row).forEach((name) => columns.includes(name) || columns.push(name));
  });
  const plain = entries.some(([, row]) => !row || typeof row !== "object");
  const heads = ["(index)", ...columns, ...(plain ? ["Values"] : [])];
  const rows = entries.slice(0, rowLimit).map(([index, row]) => {
    const isObject = row && typeof row === "object";
    return [index, ...columns.map((name) => isObject ? cellText(row[name]) : ""), ...(plain ? [isObject ? "" : cellText(row)] : [])];
  });
  add({ kind: "table", columns: heads, rows, total: entries.length });
};
let address = "";
const lineOf = (error) => {
  if (error && typeof error.lineNumber === "number" && String(error.fileName || "") === address) return error.lineNumber;
  const stack = String((error && error.stack) || "");
  const at = stack.indexOf(address + ":");
  if (!address || at < 0) return 0;
  const found = /^:(\\d+)/.exec(stack.slice(at + address.length));
  return found ? Number(found[1]) : 0;
};
const report = (error) => add({
  kind: "error",
  text: error && error.name ? error.name + ": " + error.message : "Uncaught " + show(error, 1, new Set()),
  line: lineOf(error)
});
self.addEventListener("error", (event) => { event.preventDefault(); report(event.error || { name: "Error", message: event.message }); flush(); });
self.addEventListener("unhandledrejection", (event) => { event.preventDefault(); report(event.reason); flush(); });
const tick = () => new Promise((done) => setTimeout(done, 0));
onmessage = async ({ data }) => {
  postMessage({ type: "running" });
  for (let index = 0; index < data.cells.length; index++) {
    begin(index);
    address = URL.createObjectURL(new Blob([data.cells[index]], { type: "text/javascript" }));
    try {
      importScripts(address);
    } catch (error) {
      report(error);
    }
    await tick();
    URL.revokeObjectURL(address);
    finish();
    if (failed()) break;
  }
  postMessage({ type: "done" });
};
})();
`;

const pythonWorker = `${shared}
import { loadPyodide } from "${pyodideBase}pyodide.mjs";
const helper = [
  "import ast, json, sys, traceback",
  "def new_scope():",
  "    return {'__name__': '__main__'}",
  "def run_cell(source, scope):",
  "    try:",
  "        tree = ast.parse(source, '<cell>', 'exec')",
  "        last = None",
  "        if tree.body and isinstance(tree.body[-1], ast.Expr):",
  "            last = ast.Expression(tree.body.pop().value)",
  "        exec(compile(tree, '<cell>', 'exec'), scope)",
  "        if last is not None:",
  "            value = eval(compile(last, '<cell>', 'eval'), scope)",
  "            if value is not None:",
  "                return json.dumps({'value': repr(value)})",
  "        return json.dumps({})",
  "    except BaseException as error:",
  "        line = error.lineno if isinstance(error, SyntaxError) and error.filename == '<cell>' else None",
  "        for frame in traceback.extract_tb(error.__traceback__):",
  "            if frame.filename == '<cell>':",
  "                line = frame.lineno",
  "        lines = ''.join(traceback.format_exception_only(type(error), error)).splitlines()",
  "        text = '\\\\n'.join(part for part in lines if not part.lstrip().startswith('File \\"<cell>\\"')).strip()",
  "        return json.dumps({'error': text, 'line': line})",
  "    finally:",
  "        sys.stdout.flush()",
  "        sys.stderr.flush()"
].join("\\n");
let engine = null;
const prepare = async () => {
  const pyodide = await loadPyodide({ indexURL: "${pyodideBase}" });
  pyodide.setStdout({ batched: (text) => add({ kind: "out", text: text + "\\n" }) });
  pyodide.setStderr({ batched: (text) => add({ kind: "err", text: text + "\\n" }) });
  pyodide.setStdin({ stdin: () => null });
  const tools = pyodide.globals.get("dict")();
  pyodide.runPython(helper, { globals: tools });
  return { newScope: tools.get("new_scope"), runCell: tools.get("run_cell") };
};
onmessage = async ({ data }) => {
  if (!engine) {
    postMessage({ type: "loading" });
    try {
      engine = await prepare();
    } catch (error) {
      postMessage({ type: "broken" });
      return;
    }
  }
  postMessage({ type: "running" });
  const scope = engine.newScope();
  for (let index = 0; index < data.cells.length; index++) {
    begin(index);
    const result = JSON.parse(engine.runCell(data.cells[index], scope));
    if (result.value !== undefined) add({ kind: "value", text: result.value });
    if (result.error !== undefined) add({ kind: "error", text: result.error, line: result.line || 0 });
    finish();
    if (failed()) break;
  }
  scope.destroy();
  postMessage({ type: "done" });
};
`;

const sqlWorker = `${shared}
importScripts("${sqlBase}sql-wasm.js");
let engine = null;
const cellText = (value) => value === null ? "NULL" : value instanceof Uint8Array ? "BLOB(" + value.length + ")" : String(value);
const changes = (database) => database.exec("select total_changes()")[0].values[0][0];
onmessage = async ({ data }) => {
  if (!engine) {
    postMessage({ type: "loading" });
    try {
      engine = await initSqlJs({ locateFile: (file) => "${sqlBase}" + file });
    } catch (error) {
      postMessage({ type: "broken" });
      return;
    }
  }
  postMessage({ type: "running" });
  const database = new engine.Database();
  for (let index = 0; index < data.cells.length; index++) {
    begin(index);
    const before = changes(database);
    let tables = 0;
    try {
      for (const statement of database.iterateStatements(data.cells[index])) {
        const columns = statement.getColumnNames();
        if (columns.length) {
          const rows = [];
          let total = 0;
          while (statement.step()) {
            if (rows.length < rowLimit) rows.push(statement.get().map(cellText));
            total++;
          }
          tables++;
          add({ kind: "table", columns, rows, total });
        } else {
          statement.step();
        }
      }
      const changed = changes(database) - before;
      if (!tables && changed > 0) add({ kind: "changed", count: changed });
    } catch (error) {
      add({ kind: "error", text: String((error && error.message) || error) });
    }
    finish();
    if (failed()) break;
  }
  database.close();
  postMessage({ type: "done" });
};
`;

const engines = {
  javascript: { source: javascriptWorker, type: "classic", keep: false, limit: 5000 },
  python: { source: pythonWorker, type: "module", keep: true, limit: 15000 },
  sql: { source: sqlWorker, type: "classic", keep: true, limit: 5000 }
};

const live = {};

const spawn = (engine) => {
  const url = URL.createObjectURL(new Blob([engine.source], { type: "text/javascript" }));
  const worker = new Worker(url, { type: engine.type });
  URL.revokeObjectURL(url);
  return worker;
};

const end = (language, reason) => {
  const current = live[language];
  if (!current || !current.events) return;
  const events = current.events;
  clearTimeout(current.timer);
  current.events = null;
  if (reason !== "finished" || !engines[language].keep) {
    current.worker.terminate();
    delete live[language];
  }
  events.end(reason)();
};

export const startImpl = (language, cells, events) => {
  const engine = engines[language];
  if (!engine) return;
  end(language, "halted");
  const current = live[language] || (live[language] = { worker: spawn(engine), events: null, timer: 0 });
  current.events = events;
  current.worker.onmessage = ({ data }) => {
    if (current.events !== events) return;
    if (data.type === "loading") events.loading();
    else if (data.type === "running") current.timer = setTimeout(() => end(language, "slow"), engine.limit);
    else if (data.type === "start") events.start(data.cell)();
    else if (data.type === "output") events.output(data.cell)(data.items)();
    else if (data.type === "finish") events.finish(data.cell)();
    else if (data.type === "done") end(language, "finished");
    else if (data.type === "broken") end(language, "offline");
  };
  current.worker.onerror = (event) => {
    event.preventDefault();
    end(language, "offline");
  };
  current.worker.postMessage({ cells });
};

export const stopImpl = (language) => end(language, "halted");

export const secondsImpl = (language) => (engines[language] ? engines[language].limit / 1000 : 0);
