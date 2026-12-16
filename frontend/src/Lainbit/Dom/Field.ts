export const insert = (text: string) => (): void => {
  document.execCommand("insertText", false, text);
};

export const deleteSelected = (): void => {
  document.execCommand("delete");
};
