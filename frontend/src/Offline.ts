type Waiting = Event & { waitUntil: (work: Promise<unknown>) => void };

type Fetching = Waiting & {
  request: Request;
  respondWith: (answer: Promise<Response>) => void;
};

type Scope = {
  addEventListener: {
    (type: "install" | "activate", listener: (event: Waiting) => void): void;
    (type: "fetch", listener: (event: Fetching) => void): void;
  };
  skipWaiting: () => Promise<void>;
  clients: { claim: () => Promise<void> };
  location: Location;
};

declare const LAINBIT_VERSION: string;
declare const LAINBIT_FILES: string[];
declare const LAINBIT_HOME: string;

const scope = self as unknown as Scope;
const prefix = "lainbit-offline-";
const current = prefix + LAINBIT_VERSION;
const kept = 2;

const keep = async (request: Request, response: Response): Promise<void> => {
  if (response.status === 200 && response.type === "basic") {
    const box = await caches.open(current);
    await box.put(request, response);
  }
};

const fromCache = async (request: Request): Promise<Response | undefined> =>
  (await caches.match(request, { ignoreVary: true, cacheName: current })) ??
  (await caches.match(request, { ignoreVary: true }));

const fresh = async (request: Request, fallback?: string): Promise<Response> => {
  try {
    const response = await fetch(request);
    await keep(request, response.clone());
    return response;
  } catch (problem) {
    const found =
      (await fromCache(request)) ?? (fallback ? await caches.match(fallback) : undefined);

    if (found) {
      return found;
    }

    throw problem;
  }
};

const settled = async (request: Request): Promise<Response> => {
  const found = await fromCache(request);

  if (found) {
    return found;
  }

  const response = await fetch(request);
  await keep(request, response.clone());
  return response;
};

const stale = (event: Fetching): Promise<Response> => {
  const network = fetch(event.request).then(async (response) => {
    await keep(event.request, response.clone());
    return response;
  });

  event.waitUntil(network.catch(() => undefined));
  return fromCache(event.request).then((found) => found ?? network);
};

const isFresh = (path: string): boolean =>
  path === "/" ||
  path.endsWith(".html") ||
  path.startsWith("/anatomy/") ||
  ["/app.js", "/style.css", "/roadmap.json", "/roadmap.en.json"].includes(path);

scope.addEventListener("install", (event) => {
  event.waitUntil(
    caches
      .open(current)
      .then((box) => box.addAll(LAINBIT_FILES))
      .then(() => scope.skipWaiting()),
  );
});

scope.addEventListener("activate", (event) => {
  event.waitUntil(
    caches
      .keys()
      .then((names) => {
        const ours = names.filter((name) => name.startsWith(prefix) && name !== current);
        const old = ours.slice(0, Math.max(0, ours.length - (kept - 1)));
        return Promise.all(old.map((name) => caches.delete(name)));
      })
      .then(() => scope.clients.claim()),
  );
});

scope.addEventListener("fetch", (event) => {
  const { request } = event;
  const address = new URL(request.url);

  if (request.method !== "GET" || address.origin !== scope.location.origin) {
    return;
  }

  if (request.mode === "navigate") {
    event.respondWith(fresh(request, LAINBIT_HOME));
  } else if (address.pathname.startsWith("/chunks/")) {
    event.respondWith(settled(request));
  } else if (isFresh(address.pathname)) {
    event.respondWith(fresh(request));
  } else {
    event.respondWith(stale(event));
  }
});
