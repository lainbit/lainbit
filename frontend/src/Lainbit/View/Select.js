const GAP = 6;
const EDGE = 8;
const LEAST = 140;

const isStill = () => matchMedia("(prefers-reduced-motion: reduce)").matches;

const isRaised = (panel) => "popover" in panel && panel.matches(":popover-open");

const room = () => {
  const view = window.visualViewport;
  return view === null
    ? { top: 0, left: 0, width: window.innerWidth, height: window.innerHeight }
    : { top: view.offsetTop, left: view.offsetLeft, width: view.width, height: view.height };
};

const partsOf = (root) => ({
  trigger: root.querySelector(".select-trigger"),
  panel: root.querySelector(".select-panel"),
  list: root.querySelector(".select-options"),
  search: root.querySelector(".select-search input"),
});

const measure = (root, panel, list) => {
  panel.style.width = "";
  panel.style.height = "";
  panel.style.maxHeight = "";
  const full = panel.offsetHeight - list.clientHeight + list.scrollHeight;
  return {
    width: Math.ceil(Math.max(panel.getBoundingClientRect().width, root.offsetWidth)) + 1,
    height: Math.min(full, parseFloat(getComputedStyle(panel).getPropertyValue("--tallest"))),
  };
};

const place = (root, panel, wanted, atEnd) => {
  const view = room();
  const box = root.getBoundingClientRect();
  const floor = view.top + view.height - EDGE;
  const ceiling = view.top + EDGE;
  const below = floor - box.bottom - GAP;
  const above = box.top - GAP - ceiling;
  const isAbove = wanted.height > below && above > below;
  const height = Math.min(wanted.height, Math.max(isAbove ? above : below, LEAST));
  const width = Math.min(wanted.width, view.width - 2 * EDGE);
  const top = isAbove ? box.top - GAP - height : box.bottom + GAP;
  const left = atEnd ? box.right - width : box.left;

  panel.dataset.side = isAbove ? "above" : "below";
  panel.style.width = `${width}px`;
  panel.style.height = isAbove ? `${height}px` : "";
  panel.style.maxHeight = `${height}px`;
  panel.style.top = `${Math.max(ceiling, Math.min(top, floor - height))}px`;
  panel.style.left = `${Math.max(view.left + EDGE, Math.min(left, view.left + view.width - EDGE - width))}px`;
};

const hidden = (panel) => ({
  opacity: 0,
  transform: `translateY(${panel.dataset.side === "above" ? 6 : -6}px) scale(0.97)`,
});

const lower = (panel) => {
  if (isRaised(panel)) panel.hidePopover();
  delete panel.dataset.open;
};

export const present = ({ atEnd, close }) => (root) => () => {
  const { trigger, panel, list, search } = partsOf(root);

  root.scrollIntoView({ block: "nearest", inline: "nearest" });
  for (const running of panel.getAnimations()) running.cancel();
  panel.dataset.open = "";
  if ("popover" in panel) {
    panel.popover = "manual";
    if (!isRaised(panel)) panel.showPopover();
  }

  const wanted = measure(root, panel, list);
  const follow = () => place(root, panel, wanted, atEnd);
  follow();

  const chosen = list.querySelector('[aria-selected="true"]');
  list.scrollTop = chosen === null ? 0 : chosen.offsetTop - (list.clientHeight - chosen.offsetHeight) / 2;

  const isTouch = matchMedia("(pointer: coarse)").matches;
  (search === null || isTouch ? list : search).focus({ preventScroll: true });

  if (!isStill()) {
    panel.animate([hidden(panel), { opacity: 1, transform: "none" }], {
      duration: 180,
      easing: "cubic-bezier(0.2, 1.2, 0.4, 1)",
    });
  }

  const leave = () => {
    trigger.focus({ preventScroll: true });
    close();
  };
  const onScroll = (event) => {
    if (!panel.contains(event.target)) follow();
  };
  const onPress = (event) => {
    if (!root.contains(event.target)) leave();
  };
  const onFocusOut = (event) => {
    if (event.relatedTarget !== null && !root.contains(event.relatedTarget)) close();
  };
  const sight = new IntersectionObserver((entries) => {
    if (!entries.at(-1).isIntersecting) leave();
  });

  sight.observe(root);
  window.addEventListener("scroll", onScroll, true);
  window.addEventListener("resize", follow);
  window.visualViewport?.addEventListener("resize", follow);
  window.visualViewport?.addEventListener("scroll", follow);
  document.addEventListener("pointerdown", onPress, true);
  root.addEventListener("focusout", onFocusOut);

  return () => {
    sight.disconnect();
    window.removeEventListener("scroll", onScroll, true);
    window.removeEventListener("resize", follow);
    window.visualViewport?.removeEventListener("resize", follow);
    window.visualViewport?.removeEventListener("scroll", follow);
    document.removeEventListener("pointerdown", onPress, true);
    root.removeEventListener("focusout", onFocusOut);

    if (!panel.isConnected || isStill()) return lower(panel);
    const leaving = panel.animate([{ opacity: 1, transform: "none" }, hidden(panel)], {
      duration: 110,
      easing: "ease-in",
      fill: "forwards",
    });
    leaving.onfinish = () => {
      lower(panel);
      leaving.cancel();
    };
  };
};

export const focusTrigger = (root) => () => partsOf(root).trigger.focus({ preventScroll: true });

export const showActive = (root) => () => {
  const { list } = partsOf(root);
  const option = list.querySelector(".is-active");
  if (option === null) return;
  const edge = 6;
  const top = option.offsetTop - edge;
  const bottom = option.offsetTop + option.offsetHeight + edge;
  if (top < list.scrollTop) list.scrollTop = top;
  else if (bottom > list.scrollTop + list.clientHeight) list.scrollTop = bottom - list.clientHeight;
};

export const onKeysImpl = (decide) => (event) => {
  if (event.nativeEvent.isComposing) return;
  const effect = decide({
    key: event.key,
    command: event.ctrlKey || event.metaKey,
    alt: event.altKey,
  });
  if (effect === null) {
    event.isPropagationStopped = () => true;
    return;
  }
  event.stopPropagation();
  if (event.key !== "Tab") event.preventDefault();
  effect();
};

export const onPoint = (effect) => (event) => {
  if (event.movementX !== 0 || event.movementY !== 0) effect();
};

export const keepFocus = (event) => {
  if (!(event.target instanceof HTMLInputElement)) event.preventDefault();
};

export const fold = (text) => text.normalize("NFD").replace(/\p{M}/gu, "").toLowerCase();

const typed = { text: "", timer: 0 };

export const pendingText = () => typed.text;

export const remember = (letter) => () => {
  clearTimeout(typed.timer);
  typed.timer = setTimeout(() => {
    typed.text = "";
  }, 700);
  typed.text += fold(letter);
  const isRepeated = [...typed.text].every((each) => each === typed.text[0]);
  return { text: isRepeated ? typed.text[0] : typed.text, advances: isRepeated };
};
