export const importImpl = (url: string) => (): Promise<unknown> => import(url);

export const openStoreImpl = (name: string) => (): Promise<Cache> => caches.open(name);

export const isKeptImpl = (store: Cache) => (url: string) => async (): Promise<boolean> =>
  (await store.match(url)) !== undefined;

export const storedImpl =
  (store: Cache) =>
  (url: string) =>
  (counted: (size: number) => () => void) =>
  async (): Promise<ArrayBuffer> => {
    const kept = await store.match(url);

    if (kept) {
      return kept.arrayBuffer();
    }

    const response = await fetch(url);

    if (!response.ok || !response.body) {
      throw new Error(url);
    }

    const counter = new TransformStream<Uint8Array, Uint8Array>({
      transform(chunk, controller) {
        counted(chunk.byteLength)();
        controller.enqueue(chunk);
      },
    });

    const bytes = await new Response(response.body.pipeThrough(counter)).arrayBuffer();
    await store.put(url, new Response(bytes));

    return bytes;
  };

export const objectUrl = (kind: string) => (bytes: ArrayBuffer) => (): string =>
  URL.createObjectURL(new Blob([bytes], { type: kind }));

export const textUrl = (kind: string) => (text: string) => (): string =>
  URL.createObjectURL(new Blob([text], { type: kind }));

export const revokeUrl = (url: string) => (): void => URL.revokeObjectURL(url);

export const post = (message: object) => (): void => self.postMessage(message);
