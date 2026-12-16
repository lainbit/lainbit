type Kind = "CompressionStream" | "DecompressionStream";

const chunk = 0x8000;

export const blobImpl = (kind: string) => (pieces: Uint8Array<ArrayBuffer>[]) => (): Blob =>
  new Blob(pieces, { type: kind });

export const bytesImpl = (blob: Blob) => async (): Promise<Uint8Array> =>
  new Uint8Array(await blob.arrayBuffer());

export const textImpl = (blob: Blob) => (): Promise<string> => blob.text();

export const throughImpl = (kind: Kind) => (blob: Blob) => async (): Promise<Uint8Array | null> => {
  const Stream = globalThis[kind];

  if (typeof Stream !== "function") {
    return null;
  }

  const flow = blob.stream().pipeThrough(new Stream("deflate-raw"));
  return new Uint8Array(await new Response(flow).arrayBuffer());
};

export const toBase64 = (bytes: Uint8Array): string => {
  let text = "";

  for (let start = 0; start < bytes.length; start += chunk) {
    text += String.fromCharCode(...bytes.subarray(start, start + chunk));
  }

  return btoa(text);
};

export const fromBase64 = (text: string): Uint8Array =>
  Uint8Array.from(atob(text), (letter) => letter.charCodeAt(0));
