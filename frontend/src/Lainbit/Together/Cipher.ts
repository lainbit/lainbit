type Bytes = Uint8Array<ArrayBuffer>;

const letters = "abcdefghijkmnpqrstuvwxyz23456789";
const nonceSize = 12;

const digest = async (text: string): Promise<ArrayBuffer> =>
  crypto.subtle.digest("SHA-256", new TextEncoder().encode(text));

export const randomCode = (size: number) => (): string =>
  Array.from(
    crypto.getRandomValues(new Uint8Array(size)),
    (byte) => letters[byte % letters.length],
  ).join("");

export const fingerprintImpl = (text: string) => async (): Promise<string> =>
  Array.from(new Uint8Array(await digest(text)), (byte) => byte.toString(16).padStart(2, "0")).join(
    "",
  );

export const keyImpl = (secret: string) => async (): Promise<CryptoKey> =>
  crypto.subtle.importKey("raw", await digest(secret), "AES-GCM", false, ["encrypt", "decrypt"]);

export const sealImpl = (key: CryptoKey) => (plain: Bytes) => async (): Promise<Bytes> => {
  const iv = crypto.getRandomValues(new Uint8Array(nonceSize));
  const hidden = await crypto.subtle.encrypt({ name: "AES-GCM", iv }, key, plain);
  const sealed = new Uint8Array(nonceSize + hidden.byteLength);

  sealed.set(iv);
  sealed.set(new Uint8Array(hidden), nonceSize);

  return sealed;
};

export const openImpl = (key: CryptoKey) => (sealed: Bytes) => async (): Promise<Bytes> => {
  const iv = sealed.slice(0, nonceSize);

  return new Uint8Array(
    await crypto.subtle.decrypt({ name: "AES-GCM", iv }, key, sealed.slice(nonceSize)),
  );
};
