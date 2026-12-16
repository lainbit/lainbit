type Answer = { ok: boolean; status: number; text: string };

const keepaliveLimit = 60000;

export const sendImpl =
  (method: string) => (path: string) => (body: string | null) => async (): Promise<Answer> => {
    const options: RequestInit = { method };

    if (body !== null) {
      options.body = body;
      options.headers = { "Content-Type": "application/json" };
      options.keepalive = new Blob([body]).size < keepaliveLimit;
    }

    const response = await fetch(path, options);
    const text = await response.text();

    return { ok: response.ok, status: response.status, text };
  };
