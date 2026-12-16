export const visualImpl = (): VisualViewport | null => window.visualViewport ?? null;

export const offsetTop = (view: VisualViewport) => (): number => view.offsetTop;

export const offsetLeft = (view: VisualViewport) => (): number => view.offsetLeft;

export const width = (view: VisualViewport) => (): number => view.width;

export const height = (view: VisualViewport) => (): number => view.height;

export const onLeaveView = (element: Element) => (effect: () => void) => (): (() => void) => {
  const sight = new IntersectionObserver((entries) => {
    const last = entries.at(-1);

    if (last && !last.isIntersecting) {
      effect();
    }
  });

  sight.observe(element);

  return () => sight.disconnect();
};
