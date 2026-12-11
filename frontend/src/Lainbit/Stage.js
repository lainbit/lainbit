import { flushSync } from "react-dom";

const ORDER = ["", "vestibular", "notas", "mapa", "pagina", "trilha", "assunto", "revisao", "progresso"];
const KINDS = ["is-repainting", "is-travelling", "is-diving", "is-forward", "is-backward", "is-folding", "is-dealing", "is-back", "is-away"];

let running = null;
let shown = globalThis.location?.hash ?? "";

const root = () => document.documentElement;

const isStill = () => matchMedia("(prefers-reduced-motion: reduce)").matches;

const pause = (time) => new Promise((resolve) => setTimeout(resolve, time));

const passClick = ({ target, clientX, clientY }) => {
  if (running === null || target !== root()) return;
  const { finished } = running;
  running.skipTransition();
  finished.then(() => {
    const below = document.elementFromPoint(clientX, clientY);
    if (below instanceof HTMLElement) below.focus({ preventScroll: true });
    below?.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true, clientX, clientY }));
  });
};

const play = (kinds, update, clean = () => {}) => {
  if (!document.startViewTransition || document.hidden || isStill()) {
    running?.skipTransition();
    clean();
    return update();
  }
  root().classList.remove(...KINDS);
  root().classList.add(...kinds);
  const transition = document.startViewTransition(update);
  running = transition;
  root().addEventListener("click", passClick);
  transition.ready.catch(() => {});
  transition.finished.finally(() => {
    clean();
    if (running !== transition) return;
    running = null;
    root().removeEventListener("click", passClick);
    root().classList.remove(...KINDS);
  });
};

export const open = () => {
  if (isStill()) return;
  root().classList.add("is-opening");
  setTimeout(() => root().classList.remove("is-opening"), 2600);
};

export const repaint = (update) => () => {
  const target = globalThis.event?.target;
  const button = target instanceof Element ? target.closest("button") : null;
  const box = button?.getBoundingClientRect() ?? { left: innerWidth / 2, top: innerHeight / 2, width: 0, height: 0 };
  const x = box.left + box.width / 2;
  const y = box.top + box.height / 2;
  const reach = Math.hypot(Math.max(x, innerWidth - x), Math.max(y, innerHeight - y));
  const { style } = root();
  style.setProperty("--spread-x", `${x}px`);
  style.setProperty("--spread-y", `${y}px`);
  style.setProperty("--spread-reach", `${reach}px`);
  play(["is-repainting"], update);
};

const isVisible = (element) => {
  const box = element.getBoundingClientRect();
  return box.width > 0 && box.bottom > 0 && box.top < innerHeight;
};

const coverNow = () => {
  const cover = document.querySelector("main :is(.cover, .banner)");
  return cover !== null && isVisible(cover) ? cover : null;
};

const pictureTo = (hash) => {
  const links = [...document.querySelectorAll("main a")].filter((link) => link.getAttribute("href") === hash);
  const pictures = links.map((link) => link.querySelector(":scope > .art") ?? link.closest(".subject")?.querySelector(":scope > .art"));
  return pictures.find((picture) => picture && isVisible(picture)) ?? null;
};

const placeOf = (hash) => ORDER.indexOf(hash.split("/")[1] ?? "");

const decoded = (source) => {
  const image = new Image();
  image.src = source;
  return image.decode().catch(() => {});
};

const scenesOf = (cover) => {
  const behind = getComputedStyle(cover).backgroundImage.matchAll(/url\("([^"]+)"\)/g);
  const drawings = [...cover.querySelectorAll(":scope > img")].map((image) => image.currentSrc || image.src);
  return [...[...behind].map(([, source]) => source), ...drawings];
};

const coverReady = async () => {
  for (let tries = 0; tries < 12; tries += 1) {
    const cover = document.querySelector("main :is(.cover, .banner, .review)");
    if (cover !== null) return Promise.race([Promise.all(scenesOf(cover).map(decoded)), pause(350)]);
    await pause(16);
  }
};

export const travel = (update) => () => {
  const from = shown;
  const to = location.hash;
  shown = to;
  const named = [];
  const name = (element) => {
    if (element === null) return;
    element.style.viewTransitionName = "land";
    named.push(element);
  };
  const clean = () => {
    for (const element of named) element.style.viewTransitionName = "";
  };
  const cover = coverNow();
  const opened = cover === null ? null : pictureTo(to);
  if (document.startViewTransition && !isStill()) name(opened ?? cover);
  const direction = placeOf(to) >= placeOf(from) ? "is-forward" : "is-backward";

  play(["is-travelling", opened === null ? direction : "is-diving"], async () => {
    flushSync(update);
    if (running === null) return;
    await coverReady();
    clean();
    const closed = opened === null ? pictureTo(from) : null;
    if (closed !== null && placeOf(to) < placeOf(from)) {
      root().classList.remove(direction);
      root().classList.add("is-diving");
      name(closed);
    } else {
      name(coverNow());
    }
  }, clean);
};

export const fold = (update) => () => {
  if (matchMedia("(max-width: 900px)").matches) return update();
  const cover = coverNow();
  if (cover !== null) cover.style.viewTransitionName = "land";
  play(["is-folding"], () => flushSync(update), () => {
    if (cover !== null) cover.style.viewTransitionName = "";
  });
};

export const dealImpl = (way) => (update) => () => play(["is-dealing", way], () => flushSync(update));

const scatter = (x, y, count, spread) => {
  if (isStill()) return;
  const layer = document.createElement("div");
  layer.className = "scattered";
  document.body.append(layer);
  const flights = Array.from({ length: count }, (_, index) => {
    const petal = document.createElement("span");
    const angle = -Math.PI * (0.1 + (0.8 * (index + Math.random())) / count);
    const reach = spread * (0.55 + Math.random() * 0.6);
    const [across, up] = [Math.cos(angle) * reach, Math.sin(angle) * reach];
    const turn = (Math.random() - 0.5) * 540;
    const size = 8 + Math.random() * 7;
    Object.assign(petal.style, { left: `${x}px`, top: `${y}px`, width: `${size}px`, height: `${size * 0.66}px` });
    layer.append(petal);
    return petal.animate(
      [
        { transform: "translate(-50%, -50%) scale(0.2)", opacity: 1, easing: "cubic-bezier(0.1, 0.8, 0.3, 1)" },
        { transform: `translate(${across}px, ${up}px) rotate(${turn * 0.5}deg)`, opacity: 1, offset: 0.4, easing: "cubic-bezier(0.4, 0, 0.8, 0.6)" },
        { transform: `translate(${across * 1.35 - 14}px, ${up + spread * 1.3}px) rotate(${turn}deg) scaleX(0.5)`, opacity: 0 },
      ],
      { duration: 900 + Math.random() * 500, fill: "both" },
    ).finished;
  });
  Promise.allSettled(flights).then(() => layer.remove());
};

export const petalsFrom = () => {
  const target = globalThis.event?.target;
  if (!(target instanceof Element) || target === document.body) return;
  const box = target.getBoundingClientRect();
  scatter(box.left + box.width / 2, box.top + box.height / 2, 9, 46);
};

export const shower = () => {
  const target = globalThis.event?.target;
  if (!(target instanceof Element)) return;
  const friend = document.querySelector("main .cover > .art");
  const box = (friend !== null && isVisible(friend) ? friend : target).getBoundingClientRect();
  scatter(box.left + box.width / 2, box.top + box.height / 2, 34, 170);
};
