export const encodeSegment = encodeURIComponent;

export const decodeSegment = (segment) => {
  try {
    return decodeURIComponent(segment);
  } catch {
    return segment;
  }
};

export const currentHash = () => window.location.hash;

export const setHash = (hash) => () => {
  window.location.hash = hash;
};

export const onHashChange = (effect) => () => {
  window.addEventListener("hashchange", effect);
  return () => window.removeEventListener("hashchange", effect);
};

export const todayIso = () => {
  const now = new Date();
  const pad = (n) => String(n).padStart(2, "0");
  return `${now.getFullYear()}-${pad(now.getMonth() + 1)}-${pad(now.getDate())}`;
};

export const onShiftClick = (open) => () => {
  const listener = (event) => {
    if (!event.shiftKey || !(event.target instanceof Element)) return;
    const link = event.target.closest('a[href^="#/pagina/"]');
    if (link === null) return;
    event.preventDefault();
    event.stopPropagation();
    open(link.getAttribute("href"))();
  };
  window.addEventListener("click", listener, true);
  return () => window.removeEventListener("click", listener, true);
};
