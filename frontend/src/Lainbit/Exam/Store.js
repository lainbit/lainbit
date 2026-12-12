export const freshId = () => `${Date.now().toString(36)}${Math.random().toString(36).slice(2, 5)}`;

export const onReturn = (effect) => () => {
  const listener = () => {
    if (!document.hidden) effect();
  };
  document.addEventListener("visibilitychange", listener);
  window.addEventListener("focus", listener);
  window.addEventListener("storage", listener);
  return () => {
    document.removeEventListener("visibilitychange", listener);
    window.removeEventListener("focus", listener);
    window.removeEventListener("storage", listener);
  };
};

export const onNumber = (effect) => (event) => {
  const digits = event.target.value.replace(/\D/g, "").slice(0, 4);
  effect(digits === "" ? 0 : Number(digits))();
};
