export const isSupported = (): boolean => typeof document.startViewTransition === "function";

export const startImpl = (update: () => Promise<void>) => (): ViewTransition =>
  document.startViewTransition(update);

export const skip = (transition: ViewTransition) => (): void => transition.skipTransition();

export const readyImpl = (transition: ViewTransition) => (): Promise<void> => transition.ready;

export const finishedImpl = (transition: ViewTransition) => (): Promise<void> =>
  transition.finished;
