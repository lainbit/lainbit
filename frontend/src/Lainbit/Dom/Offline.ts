const start = (): void => {
  void navigator.serviceWorker.register("sw.js").catch(() => undefined);
};

export const register = (): void => {
  if (!("serviceWorker" in navigator)) {
    return;
  }

  if (document.readyState === "complete") {
    start();
  } else {
    window.addEventListener("load", start, { once: true });
  }
};
