const toBase64Url = (bytes) => {
  let text = "";
  for (let index = 0; index < bytes.length; index += 0x8000) {
    text += String.fromCharCode.apply(null, bytes.subarray(index, index + 0x8000));
  }
  return btoa(text).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
};

const fromBase64Url = (code) => {
  const padded = code.replace(/-/g, "+").replace(/_/g, "/") + "===".slice((code.length + 3) % 4);
  return Uint8Array.from(atob(padded), (letter) => letter.charCodeAt(0));
};

const through = async (bytes, stream) => new Uint8Array(await new Response(new Blob([bytes]).stream().pipeThrough(stream)).arrayBuffer());

export const packImpl = (text) => () =>
  through(new TextEncoder().encode(text), new CompressionStream("deflate-raw")).then(toBase64Url);

export const unpackImpl = (code) => () =>
  through(fromBase64Url(code), new DecompressionStream("deflate-raw")).then((bytes) => new TextDecoder().decode(bytes));
