type Spot = { node: Node; offset: number };

type CaretPosition = { offsetNode: Node; offset: number };

type CaretDocument = Document & {
  caretPositionFromPoint?: (x: number, y: number) => CaretPosition | null;
  caretRangeFromPoint?: (x: number, y: number) => Range | null;
};

export const create = (): Range => document.createRange();

export const setStart = (node: Node) => (offset: number) => (range: Range) => (): void =>
  range.setStart(node, offset);

export const setEnd = (node: Node) => (offset: number) => (range: Range) => (): void =>
  range.setEnd(node, offset);

export const aroundContents = (node: Node) => (range: Range) => (): void =>
  range.selectNodeContents(node);

export const box = (range: Range) => (): DOMRect =>
  range.getClientRects()[0] ?? range.getBoundingClientRect();

export const isBefore = (node: Node) => (range: Range) => (): boolean =>
  range.comparePoint(node, 0) === 0;

export const spotAtImpl = (x: number) => (y: number) => (): Spot | null => {
  const page: CaretDocument = document;

  if (page.caretPositionFromPoint) {
    const found = page.caretPositionFromPoint(x, y);
    return found ? { node: found.offsetNode, offset: found.offset } : null;
  }

  if (page.caretRangeFromPoint) {
    const found = page.caretRangeFromPoint(x, y);
    return found ? { node: found.startContainer, offset: found.startOffset } : null;
  }

  return null;
};

export const chosenImpl = () => {
  const selection = getSelection();

  return {
    isCollapsed: selection?.isCollapsed ?? true,
    anchorNode: selection?.anchorNode ?? null,
    anchorOffset: selection?.anchorOffset ?? 0,
    focusNode: selection?.focusNode ?? null,
    focusOffset: selection?.focusOffset ?? 0,
  };
};

export const clear = (): void => {
  getSelection()?.removeAllRanges();
};
