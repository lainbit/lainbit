export type Lens = { by: (factor: number) => void; reset: () => void; dispose: () => void };

const limit = 6;

export const lensImpl = (element: HTMLElement) => (): Lens => {
  const pointers = new Map<number, { x: number; y: number }>();
  let zoom = 1;
  let x = 0;
  let y = 0;
  let travelled = 0;

  const apply = (): void => {
    const { clientWidth, clientHeight } = element;
    const wide = ((zoom - 1) * clientWidth) / 2;
    const tall = ((zoom - 1) * clientHeight) / 2;
    x = Math.min(wide, Math.max(-wide, x));
    y = Math.min(tall, Math.max(-tall, y));
    element.style.setProperty("--zoom", `${zoom}`);
    element.style.setProperty("--x", `${x}px`);
    element.style.setProperty("--y", `${y}px`);
  };

  const around = (factor: number, atX: number, atY: number): void => {
    const next = Math.min(limit, Math.max(1, zoom * factor));
    const change = next / zoom;
    x = atX - (atX - x) * change;
    y = atY - (atY - y) * change;
    zoom = next;
    apply();
  };

  const middle = (clientX: number, clientY: number): [number, number] => {
    const edge = element.getBoundingClientRect();
    return [clientX - edge.left - edge.width / 2, clientY - edge.top - edge.height / 2];
  };

  const wheel = (event: WheelEvent): void => {
    event.preventDefault();
    around(Math.exp(-event.deltaY * 0.0015), ...middle(event.clientX, event.clientY));
  };

  const down = (event: PointerEvent): void => {
    if (pointers.size === 0) {
      travelled = 0;
    }

    pointers.set(event.pointerId, { x: event.clientX, y: event.clientY });
  };

  const move = (event: PointerEvent): void => {
    const before = pointers.get(event.pointerId);

    if (!before) {
      return;
    }

    const others = [...pointers].filter(([id]) => id !== event.pointerId).map(([, at]) => at);
    const other = others[0];
    travelled += Math.hypot(event.clientX - before.x, event.clientY - before.y);
    pointers.set(event.pointerId, { x: event.clientX, y: event.clientY });

    if (other) {
      const old = Math.hypot(before.x - other.x, before.y - other.y);
      const now = Math.hypot(event.clientX - other.x, event.clientY - other.y);

      if (old > 0) {
        around(now / old, ...middle((event.clientX + other.x) / 2, (event.clientY + other.y) / 2));
      }
    } else if (zoom > 1) {
      x += event.clientX - before.x;
      y += event.clientY - before.y;
      apply();
    }
  };

  const up = (event: PointerEvent): void => {
    pointers.delete(event.pointerId);
  };

  const click = (event: MouseEvent): void => {
    if (travelled > 8) {
      event.stopPropagation();
      travelled = 0;
    }
  };

  element.addEventListener("wheel", wheel, { passive: false });
  element.addEventListener("pointerdown", down);
  window.addEventListener("pointermove", move);
  window.addEventListener("pointerup", up);
  window.addEventListener("pointercancel", up);
  element.addEventListener("click", click, true);

  return {
    by: (factor) => around(factor, 0, 0),
    reset: () => {
      zoom = 1;
      apply();
    },
    dispose: () => {
      element.removeEventListener("wheel", wheel);
      element.removeEventListener("pointerdown", down);
      window.removeEventListener("pointermove", move);
      window.removeEventListener("pointerup", up);
      window.removeEventListener("pointercancel", up);
      element.removeEventListener("click", click, true);
    },
  };
};

export const byImpl = (lens: Lens) => (factor: number) => (): void => lens.by(factor);

export const resetImpl = (lens: Lens) => (): void => lens.reset();

export const disposeImpl = (lens: Lens) => (): void => lens.dispose();
