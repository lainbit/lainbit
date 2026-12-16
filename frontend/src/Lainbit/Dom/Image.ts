export const decodeImpl = (image: HTMLImageElement) => (): Promise<void> => image.decode();

export const shrinkImpl = (largest: number) => (file: File) => async (): Promise<Blob> => {
  const bitmap = await createImageBitmap(file);
  const scale = Math.min(1, largest / Math.max(1, bitmap.width, bitmap.height));
  const width = Math.round(bitmap.width * scale);
  const height = Math.round(bitmap.height * scale);

  const canvas = new OffscreenCanvas(width, height);
  canvas.getContext("2d")?.drawImage(bitmap, 0, 0, width, height);
  bitmap.close();

  return canvas.convertToBlob({ type: "image/webp", quality: 0.84 });
};
