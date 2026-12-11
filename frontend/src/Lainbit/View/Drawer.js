const REACHABLE = "button, summary, textarea, input, select, a[href], [tabindex='0']";

const isShown = (element) => element.checkVisibility?.() ?? element.offsetParent !== null;

const goBackTo = (opener, block, fallback) => {
  if (opener !== null && opener !== document.body && opener.isConnected) return opener.focus({ preventScroll: true });
  const text = block?.isConnected ? block.querySelector(".block-text") : null;
  if (text !== null) return text.click();
  document.getElementById(fallback)?.focus({ preventScroll: true });
};

export const hold = (id) => (fallback) => (close) => () => {
  const drawer = document.getElementById(id);
  const opener = document.activeElement;
  const block = opener?.closest(".block") ?? null;

  const isOutside = ({ target }) =>
    target instanceof Element && target !== document.documentElement && !drawer.contains(target) && target.closest(".error-bar") === null;

  let isDraggingOut = false;

  const onPress = ({ target }) => {
    isDraggingOut = drawer.contains(target);
  };

  const onClick = (event) => {
    if (isDraggingOut || !isOutside(event)) return;
    event.preventDefault();
    event.stopPropagation();
    close();
  };

  const onTab = (event) => {
    const stops = [...drawer.querySelectorAll(REACHABLE)].filter(isShown);
    const last = event.shiftKey ? stops[0] : stops.at(-1);
    const isIn = drawer.contains(document.activeElement);
    const isAtStart = event.shiftKey && document.activeElement === drawer;
    if (isIn && !isAtStart && document.activeElement !== last) return;
    event.preventDefault();
    (event.shiftKey ? stops.at(-1) : stops[0])?.focus();
  };

  const onKey = (event) => {
    if (event.key === "Escape" && !event.isComposing) {
      event.stopPropagation();
      event.preventDefault();
      return close();
    }
    if (event.key === "Tab") return onTab(event);
    if (!drawer.contains(event.target)) keepKey(event);
  };

  const keepKey = (event) => {
    if (!event.ctrlKey && !event.metaKey && !event.altKey) event.stopPropagation();
  };

  window.addEventListener("mousedown", onPress, true);
  window.addEventListener("click", onClick, true);
  window.addEventListener("keydown", onKey, true);
  drawer.addEventListener("keydown", keepKey);
  drawer.focus({ preventScroll: true });

  return () => {
    window.removeEventListener("mousedown", onPress, true);
    window.removeEventListener("click", onClick, true);
    window.removeEventListener("keydown", onKey, true);
    drawer.removeEventListener("keydown", keepKey);
    goBackTo(opener, block, fallback);
  };
};

export const onToggleKey = (key) => (toggle) => () => {
  const listener = (event) => {
    if (!(event.ctrlKey || event.metaKey) || event.altKey || event.key !== key) return;
    event.preventDefault();
    if (!event.repeat) toggle();
  };
  window.addEventListener("keydown", listener);
  return () => window.removeEventListener("keydown", listener);
};

export const pullDown = (id) => (close) => () => {
  const drawer = document.getElementById(id);
  const grip = drawer.querySelector(":scope > header");
  let pull = null;

  const start = (event) => {
    if (!event.isPrimary || event.target.closest("button") || !matchMedia("(max-width: 760px)").matches) return;
    pull = { from: event.clientY, at: event.clientY, time: event.timeStamp, speed: 0 };
    grip.setPointerCapture(event.pointerId);
    drawer.style.transition = "none";
  };

  const move = (event) => {
    if (pull === null) return;
    const elapsed = Math.max(event.timeStamp - pull.time, 1);
    pull = { from: pull.from, at: event.clientY, time: event.timeStamp, speed: (event.clientY - pull.at) / elapsed };
    drawer.style.transform = `translateY(${Math.max(pull.at - pull.from, 0)}px)`;
  };

  const end = (event) => {
    if (pull === null) return;
    const distance = pull.at - pull.from;
    const isThrown = pull.speed > 0.5 && event.timeStamp - pull.time < 80;
    pull = null;
    drawer.style.transition = "";
    drawer.style.transform = "";
    if (event.type === "pointerup" && distance > 0 && (isThrown || distance > drawer.offsetHeight / 4)) close();
  };

  const listeners = { pointerdown: start, pointermove: move, pointerup: end, pointercancel: end };
  for (const [name, listener] of Object.entries(listeners)) grip.addEventListener(name, listener);
  return () => {
    for (const [name, listener] of Object.entries(listeners)) grip.removeEventListener(name, listener);
  };
};
