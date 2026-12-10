const KEEPALIVE_LIMIT = 60_000;

export const requestImpl = async (method, path, body) => {
  const options = { method };
  if (body !== null) {
    options.body = body;
    options.headers = { "Content-Type": "application/json" };
    options.keepalive = new Blob([body]).size < KEEPALIVE_LIMIT;
  }
  const response = await fetch(path, options);
  const text = await response.text();
  if (!response.ok) throw new Error(text || `Erro HTTP ${response.status}`);
  return text;
};
