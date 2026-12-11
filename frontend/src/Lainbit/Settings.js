export const paint = ({ css = "", ...choices }) => () => {
  Object.assign(document.documentElement.dataset, choices);

  let sheet = document.getElementById("custom-css");
  if (sheet === null) {
    sheet = document.createElement("style");
    sheet.id = "custom-css";
    document.head.append(sheet);
  }
  sheet.textContent = css;
};

export const changesColors = ({ theme, accent }) => () => {
  const shown = document.documentElement.dataset;
  return shown.theme !== undefined && (shown.theme !== theme || shown.accent !== accent);
};
