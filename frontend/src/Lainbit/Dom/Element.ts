export const focusQuietly = (element: HTMLElement) => (): void =>
  element.focus({ preventScroll: true });

export const computedStyle = (name: string) => (element: Element) => (): string =>
  getComputedStyle(element).getPropertyValue(name);

export const media = (query: string) => (): boolean => matchMedia(query).matches;

export const elementAtImpl = (x: number) => (y: number) => (): Element | null =>
  document.elementFromPoint(x, y);

export const datumImpl = (name: string) => (element: HTMLElement) => (): string | null =>
  element.dataset[name] ?? null;

export const setDatum = (name: string) => (value: string) => (element: HTMLElement) => (): void => {
  element.dataset[name] = value;
};

export const scrollIntoView = (options: ScrollIntoViewOptions) => (element: Element) => (): void =>
  element.scrollIntoView(options);
