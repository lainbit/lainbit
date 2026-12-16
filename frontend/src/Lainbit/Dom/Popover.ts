const isOpen = (panel: HTMLElement): boolean => panel.matches(":popover-open");

export const raise = (panel: HTMLElement) => (): void => {
  if (!("showPopover" in panel)) {
    return;
  }

  panel.popover = "manual";

  if (!isOpen(panel)) {
    panel.showPopover();
  }
};

export const lower = (panel: HTMLElement) => (): void => {
  if ("hidePopover" in panel && isOpen(panel)) {
    panel.hidePopover();
  }
};
