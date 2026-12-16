type Stoppable = Event & { isPropagationStopped?: () => boolean };

type Movement = { x: number; y: number };

export const stopReact = (event: Stoppable) => (): void => {
  event.isPropagationStopped = () => true;
};

export const movement = (event: MouseEvent) => (): Movement => ({
  x: event.movementX ?? 0,
  y: event.movementY ?? 0,
});
