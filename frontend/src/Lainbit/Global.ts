export const now = (): number => performance.now();

export const keepStorage = (): void => {
  void navigator.storage?.persist?.();
};
