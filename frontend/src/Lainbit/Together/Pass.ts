type Bytes = Uint8Array<ArrayBuffer>;

type Saved = { pair: CryptoKeyPair; chain: string };

const database = "lainbit-together";
const shelf = "passes";
const letters = "abcdefghijkmnpqrstuvwxyz23456789";
const curve = { name: "ECDSA", namedCurve: "P-256" } as const;
const signing = { name: "ECDSA", hash: "SHA-256" } as const;

const opened = (): Promise<IDBDatabase> =>
  new Promise((resolve, reject) => {
    const request = indexedDB.open(database, 1);
    request.onupgradeneeded = () => {
      request.result.createObjectStore(shelf);
    };
    request.onsuccess = () => resolve(request.result);
    request.onerror = () => reject(request.error);
  });

const stored = async <T>(
  kind: IDBTransactionMode,
  action: (store: IDBObjectStore) => IDBRequest<T>,
): Promise<T> => {
  const base = await opened();

  try {
    return await new Promise<T>((resolve, reject) => {
      const transaction = base.transaction(shelf, kind);
      const request = action(transaction.objectStore(shelf));

      transaction.oncomplete = () => resolve(request.result);
      transaction.onabort = () => reject(transaction.error);
    });
  } finally {
    base.close();
  }
};

export const forgeImpl = async (): Promise<CryptoKeyPair> =>
  crypto.subtle.generateKey(curve, false, ["sign", "verify"]);

export const publicImpl = (pair: CryptoKeyPair) => async (): Promise<Bytes> =>
  new Uint8Array(await crypto.subtle.exportKey("raw", pair.publicKey));

export const signImpl = (pair: CryptoKeyPair) => (plain: Bytes) => async (): Promise<Bytes> =>
  new Uint8Array(await crypto.subtle.sign(signing, pair.privateKey, plain));

export const checkImpl =
  (key: Bytes) => (seal: Bytes) => (plain: Bytes) => async (): Promise<boolean> =>
    crypto.subtle.verify(
      signing,
      await crypto.subtle.importKey("raw", key, curve, false, ["verify"]),
      seal,
      plain,
    );

export const spellImpl = (size: number) => (plain: Bytes) => async (): Promise<string> =>
  Array.from(
    new Uint8Array(await crypto.subtle.digest("SHA-256", plain)).slice(0, size),
    (byte) => letters[byte % letters.length],
  ).join("");

export const recallImpl = (code: string) => async (): Promise<Saved | null> =>
  (await stored<Saved | undefined>("readonly", (store) => store.get(code))) ?? null;

export const keepImpl = (code: string) => (saved: Saved) => async (): Promise<void> => {
  await stored("readwrite", (store) => store.put(saved, code));
};
