import katex from "katex";

const textsIn = (root) => {
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
  const texts = [];
  while (walker.nextNode()) texts.push(walker.currentNode);
  return texts;
};

const charactersOf = (area) => {
  const mirror = area.previousElementSibling;
  if (!mirror?.classList.contains("block-mirror")) return null;

  const range = document.createRange();
  return textsIn(mirror).flatMap((text) =>
    Array.from({ length: text.length }, (_, index) => {
      range.setStart(text, index);
      range.setEnd(text, index + 1);
      const box = range.getClientRects()[0] ?? range.getBoundingClientRect();
      return { x: box.left, y: box.top + box.height / 2 };
    }));
};

const sharesLine = (area, a, b) => Math.abs(a.y - b.y) < parseFloat(getComputedStyle(area).lineHeight) / 2;

const verticalKeys = ["ArrowUp", "ArrowDown"];
let column = null;

const linesAround = (area, key) => {
  const characters = verticalKeys.includes(key) ? charactersOf(area) : null;
  if (characters === null) return { first: true, last: true };

  const start = characters[area.selectionStart];
  const end = characters[area.selectionEnd];
  column ??= (area.selectionDirection === "backward" ? start : end).x;
  return {
    first: sharesLine(area, start, characters[0]),
    last: sharesLine(area, end, characters.at(-1)),
  };
};

export const keyHandlerImpl = (decide) => (event) => {
  if (event.nativeEvent.isComposing) return;

  const area = event.target;
  if (!verticalKeys.includes(event.key)) column = null;
  const effect = decide({
    key: event.key,
    shift: event.shiftKey,
    alt: event.altKey,
    command: event.ctrlKey || event.metaKey,
    value: area.value,
    start: area.selectionStart,
    end: area.selectionEnd,
    ...linesAround(area, event.key),
  });

  if (effect !== null) {
    event.preventDefault();
    effect();
  }
};

export const focusAt = (id) => (offset) => () => {
  const area = document.getElementById(id);
  if (area === null) return;
  area.focus();
  area.setSelectionRange?.(offset, offset);
};

export const selectAt = (id) => (start) => (end) => () => {
  const area = document.getElementById(id);
  if (area === null) return;
  area.focus();
  area.setSelectionRange?.(start, end);
};

export const landOn = (id) => (onLastLine) => () => {
  const area = document.getElementById(id);
  if (area === null) return;
  area.focus();
  const characters = charactersOf(area);
  if (characters === null) return;

  const edge = onLastLine ? characters.at(-1) : characters[0];
  const distance = ({ x }) => Math.abs(x - (column ?? edge.x));
  const offset = characters.reduce(
    (best, character, index) =>
      sharesLine(area, character, edge) && (best === null || distance(character) < distance(characters[best])) ? index : best,
    null,
  );
  area.setSelectionRange(offset, offset);
};

const spotAt = (event) => {
  if (document.caretPositionFromPoint) {
    const found = document.caretPositionFromPoint(event.clientX, event.clientY);
    return found && { node: found.offsetNode, offset: found.offset };
  }
  const found = document.caretRangeFromPoint?.(event.clientX, event.clientY);
  return found && { node: found.startContainer, offset: found.startOffset };
};

const afterFormula = (source, from) => {
  const open = source.indexOf("$", from);
  if (open < 0) return from;
  const mark = source.startsWith("$$", open) ? "$$" : "$";
  const close = source.indexOf(mark, open + mark.length);
  return close < 0 ? source.length : close + mark.length;
};

const sourceOffset = (source, root, spot) => {
  if (!spot || !root.contains(spot.node) || root.querySelector(".placeholder")) return source.length;

  const before = document.createRange();
  before.selectNodeContents(root);
  before.setEnd(spot.node, spot.offset);

  let at = 0;
  let formula = null;
  for (const text of textsIn(root)) {
    if (before.comparePoint(text, 0) !== 0) break;
    const around = text.parentElement.closest(".katex");
    if (around !== null) {
      if (around !== formula) at = afterFormula(source, at);
      formula = around;
      continue;
    }
    const shown = text === spot.node ? text.data.slice(0, spot.offset) : text.data;
    for (const character of shown) {
      const found = source.indexOf(character, at);
      if (found >= 0) at = found + character.length;
    }
  }
  return at;
};

export const onPointImpl = (source) => (effect) => (event) => {
  const root = event.currentTarget;
  const selection = window.getSelection();
  const isDragged = !selection.isCollapsed && root.contains(selection.anchorNode) && root.contains(selection.focusNode);
  const spots = isDragged
    ? [{ node: selection.anchorNode, offset: selection.anchorOffset }, { node: selection.focusNode, offset: selection.focusOffset }]
    : [spotAt(event)];
  const offsets = spots.map((spot) => sourceOffset(source, root, spot));
  selection.removeAllRanges();
  column = null;
  effect({ start: Math.min(...offsets), end: Math.max(...offsets) })();
};

export const onLeave = (effect) => (event) => {
  if (document.activeElement !== event.target) effect();
};

export const onSweep = (effect) => (event) => {
  if (event.buttons !== 1) return;
  window.getSelection().removeAllRanges();
  effect();
};

export const onPressOutside = (effect) => () => {
  const listener = (event) => {
    if (event.target.closest(".block, .selection-bar, .popover-layer, .top-bar") === null) effect();
  };
  window.addEventListener("mousedown", listener);
  return () => window.removeEventListener("mousedown", listener);
};

export const onLooseHistory = (undo) => (redo) => () => {
  const listener = (event) => {
    if (event.defaultPrevented || event.altKey || !(event.ctrlKey || event.metaKey)) return;
    if (event.target instanceof Element && event.target.closest("input, textarea, [contenteditable]")) return;
    const key = event.key.toLowerCase();
    if (key !== "z" && key !== "y") return;
    event.preventDefault();
    (key === "y" || event.shiftKey ? redo : undo)();
  };
  window.addEventListener("keydown", listener);
  return () => window.removeEventListener("keydown", listener);
};

export const watchSelection = (id) => (effect) => () => {
  let isPressing = false;

  const measure = () => {
    const area = document.getElementById(id);
    if (area === null || isPressing) return;
    const { selectionStart: start, selectionEnd: end } = area;
    if (document.activeElement !== area || start === end) return effect(null)();

    const frame = area.parentElement.getBoundingClientRect();
    const characters = charactersOf(area).slice(start, end);
    const line = characters.filter((character) => sharesLine(area, character, characters[0]));
    const half = parseFloat(getComputedStyle(area).lineHeight) / 2;
    const isBelow = characters[0].y - half < 130;
    effect({
      x: (line[0].x + line.at(-1).x) / 2 - frame.left,
      y: isBelow ? characters.at(-1).y + half - frame.top : characters[0].y - half - frame.top,
      isBelow,
      start,
      end,
    })();
  };

  const onPress = (event) => {
    isPressing = event.target.closest(".bubble") === null;
  };
  const onRelease = () => {
    isPressing = false;
    setTimeout(measure, 0);
  };

  document.addEventListener("selectionchange", measure, true);
  window.addEventListener("pointerdown", onPress, true);
  window.addEventListener("pointerup", onRelease, true);
  window.addEventListener("keyup", measure);
  return () => {
    document.removeEventListener("selectionchange", measure, true);
    window.removeEventListener("pointerdown", onPress, true);
    window.removeEventListener("pointerup", onRelease, true);
    window.removeEventListener("keyup", measure);
  };
};

export const keepInView = (id) => () => {
  const element = document.getElementById(id);
  if (element === null) return;
  element.style.translate = "";
  const main = element.closest("main, .beside") ?? document.body;
  const room = main.getBoundingClientRect();
  const box = element.getBoundingClientRect();
  const left = Math.max(room.left, 0) + 10;
  const right = Math.min(room.right, window.innerWidth) - 10;
  const shift = box.left < left ? left - box.left : Math.min(0, right - box.right);
  element.style.translate = `${shift}px 0`;
};

export const liftIntoView = (id) => () => {
  const element = document.getElementById(id);
  if (element === null) return;
  element.classList.remove("is-above");
  element.style.marginBlock = "";
  if (element.getBoundingClientRect().bottom <= window.innerHeight - 12) return;
  element.classList.add("is-above");
  const { top } = element.getBoundingClientRect();
  if (top < 12) element.style.marginBottom = `${top - 12}px`;
};

export const focusTitle = (id) => () => {
  const title = document.getElementById(id)?.closest(".writing")?.querySelector("#page-title");
  if (!title) return;
  title.focus();
  title.setSelectionRange(title.value.length, title.value.length);
};

let awaited = null;

export const awaitWriting = (name) => () => {
  awaited = name;
};

export const isAwaited = (name) => () => {
  if (awaited !== name) return false;
  awaited = null;
  return true;
};

export const now = () => performance.now();

const foldsKey = (name) => `lainbit.folded.${name}`;

export const foldsOf = (name) => () => {
  try {
    const folds = JSON.parse(localStorage.getItem(foldsKey(name)));
    return Array.isArray(folds) ? folds : [];
  } catch {
    return [];
  }
};

export const keepFolds = (name) => (texts) => () => {
  try {
    if (texts.length === 0) localStorage.removeItem(foldsKey(name));
    else localStorage.setItem(foldsKey(name), JSON.stringify(texts));
  } catch {}
};

export const selectionIn = (id) => () => {
  const area = document.getElementById(id);
  return { start: area?.selectionStart ?? 0, end: area?.selectionEnd ?? 0 };
};

export const onWindowKeyImpl = (decide) => () => {
  const listener = (event) => {
    if (event.repeat || event.ctrlKey || event.metaKey || event.altKey) return;
    if (event.target instanceof Element && event.target.closest("input, textarea")) return;
    const effect = decide(event.key);
    if (effect !== null) {
      event.preventDefault();
      effect();
    }
  };
  window.addEventListener("keydown", listener);
  return () => window.removeEventListener("keydown", listener);
};

export const onPageHide = (effect) => () => {
  window.addEventListener("pagehide", effect);
  return () => window.removeEventListener("pagehide", effect);
};

export const mathHtml = (displayMode) => (source) =>
  katex.renderToString(source, { displayMode, throwOnError: false });

export const onEditImpl = (effect) => (event) =>
  effect({ value: event.target.value, caret: event.target.selectionStart })();

export const onShortcut = (letter) => (effect) => () => {
  const listener = (event) => {
    if (!(event.ctrlKey || event.metaKey) || event.altKey || event.key.toLowerCase() !== letter) return;
    event.preventDefault();
    effect();
  };
  window.addEventListener("keydown", listener);
  return () => window.removeEventListener("keydown", listener);
};

const dateOf = (name) => {
  const parts = /^(\d{4})-(\d{2})-(\d{2})$/.exec(name);
  return parts === null ? null : new Date(Number(parts[1]), Number(parts[2]) - 1, Number(parts[3]));
};

export const pageTitle = (name) => {
  const day = dateOf(name);
  if (day === null) return name;
  const label = day.toLocaleDateString("pt-BR", { weekday: "long", day: "numeric", month: "long" });
  return label[0].toUpperCase() + label.slice(1);
};

export const reveal = (id) => () =>
  document.getElementById(id)?.scrollIntoView({ block: "nearest" });

export const startWriting = (id) => () => {
  const notes = document.getElementById(id);
  notes?.scrollIntoView({ block: "start" });
  notes?.querySelector(".write-here")?.click();
};

export const placeMenu = (id) => () => {
  const menu = document.getElementById(id);
  if (menu === null) return;
  const line = menu.parentElement.getBoundingClientRect();
  const below = window.innerHeight - line.bottom - 24;
  const above = line.top - 84;
  const isAbove = below < Math.min(menu.scrollHeight, 340) && above > below;
  menu.classList.toggle("is-above", isAbove);
  menu.style.maxHeight = `${Math.max(140, Math.min(340, isAbove ? above : below))}px`;
};

export const journalDayImpl = (name) => {
  const parts = /^\d{4}-\d{2}-(\d{2})$/.exec(name);
  return parts === null ? null : String(Number(parts[1]));
};

export const weekday = (name) =>
  dateOf(name)?.toLocaleDateString("pt-BR", { weekday: "short" }).replace(".", "") ?? "";

export const lastDays = (count) => (today) =>
  Array.from({ length: count }, (_, index) => {
    const day = dateOf(today);
    day.setDate(day.getDate() - (count - 1 - index));
    return day.toLocaleDateString("sv-SE");
  });

export const storedImpl = (key) => () => localStorage.getItem(key);

export const store = (key) => (value) => () => localStorage.setItem(key, value);

export const onDragOver = (effect) => (event) => {
  event.preventDefault();
  event.stopPropagation();
  const box = event.currentTarget.getBoundingClientRect();
  effect((event.clientY - box.top) / box.height)();
};

export const onEscape = (effect) => () => {
  const listener = (event) => {
    if (event.key === "Escape") effect();
  };
  window.addEventListener("keydown", listener);
  return () => window.removeEventListener("keydown", listener);
};

export const onBlockKeyImpl = (decide) => (event) => {
  if (event.target !== event.currentTarget) return;
  const effect = decide({
    key: event.key,
    shift: event.shiftKey,
    alt: event.altKey,
    command: event.ctrlKey || event.metaKey,
  });
  if (effect !== null) {
    event.preventDefault();
    effect();
  }
};

export const onPasteLines = (effect) => (event) => {
  const area = event.target;
  const text = event.clipboardData.getData("text/plain").replaceAll("\r", "");
  const isInsideFence = area.value.slice(0, area.selectionStart).split("```").length % 2 === 0;
  if (isInsideFence) return;
  const chosen = area.value.slice(area.selectionStart, area.selectionEnd);
  if (chosen !== "" && !chosen.includes("\n") && /^https?:\/\/[^\s()]+$/.test(text.trim())) {
    event.preventDefault();
    document.execCommand("insertText", false, `[${chosen}](${text.trim()})`);
    return;
  }
  if (!text.includes("\n")) return;
  event.preventDefault();
  if (text.trim().includes("\n")) effect(text)({ start: area.selectionStart, end: area.selectionEnd })();
  else document.execCommand("insertText", false, text.replaceAll("\n", ""));
};

export const onBlockPaste = (effect) => (event) => {
  if (event.target !== event.currentTarget) return;
  const text = event.clipboardData.getData("text/plain").replaceAll("\r", "");
  if (text.trim() === "") return;
  event.preventDefault();
  effect(text)();
};

export const onPress = (plain) => (shifted) => (event) => {
  if (event.button !== 0 || event.target.closest("a, button, input, select") !== null) return;
  if (event.shiftKey) {
    event.preventDefault();
    shifted();
  } else plain();
};

export const copyText = (text) => () => {
  navigator.clipboard?.writeText(text);
};

export const blur = (id) => () => document.getElementById(id)?.blur();

export const onAltShortcut = (code) => (effect) => () => {
  const listener = (event) => {
    if (!event.altKey || event.ctrlKey || event.metaKey || event.code !== code) return;
    event.preventDefault();
    effect();
  };
  window.addEventListener("keydown", listener);
  return () => window.removeEventListener("keydown", listener);
};

export const isNarrow = () => window.matchMedia("(max-width: 900px)").matches;

export const onMenu = (effect) => (event) => {
  event.preventDefault();
  event.stopPropagation();
  const box = event.currentTarget.getBoundingClientRect();
  const spot = event.type === "contextmenu" ? { x: event.clientX, y: event.clientY } : { x: box.left, y: box.bottom };
  effect(spot)();
};

export const hour = () => new Date().getHours();
