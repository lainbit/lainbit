export const putImpl =
  (name: string) => (address: string) => (blob: Blob) => async (): Promise<void> => {
    const box = await caches.open(name);
    await box.put(address, new Response(blob));
  };

export const matchImpl = (name: string) => (address: string) => async (): Promise<Blob | null> => {
  const box = await caches.open(name);
  const found = await box.match(address);
  return found ? found.blob() : null;
};
