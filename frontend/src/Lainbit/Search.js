export const simplify = (text) => text.normalize("NFD").replace(/\p{M}/gu, "").toLowerCase().trim();
