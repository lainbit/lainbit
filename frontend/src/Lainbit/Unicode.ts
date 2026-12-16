type Form = "NFC" | "NFD";

export const normalizeWith =
  (form: Form) =>
  (text: string): string =>
    text.normalize(form);
