const chosen = () => {
  try {
    return JSON.parse(globalThis.localStorage.getItem("lainbit.settings") || "{}").language;
  } catch {
    return undefined;
  }
};

const spoken = () => (globalThis.navigator?.languages ?? [globalThis.navigator?.language ?? ""]);

export const detected = () => {
  const saved = chosen();
  if (saved === "pt" || saved === "en") return saved;
  return spoken().some((tag) => /^pt\b/i.test(tag)) ? "pt" : "en";
};

export const numberImpl = (tag, value) => new Intl.NumberFormat(tag).format(value);

export const listImpl = (tag, items) => new Intl.ListFormat(tag, { style: "long", type: "conjunction" }).format(items);
