export const animateImpl =
  (frames: Keyframe[]) =>
  (timing: KeyframeAnimationOptions) =>
  (element: Element) =>
  (): Animation =>
    element.animate(frames, timing);

export const finishedImpl = (animation: Animation) => (): Promise<Animation> => animation.finished;

export const onFinish = (animation: Animation) => (effect: () => void) => (): void => {
  animation.addEventListener("finish", () => effect());
};

export const cancel = (animation: Animation) => (): void => animation.cancel();

export const cancelAll = (element: Element) => (): void => {
  for (const animation of element.getAnimations()) {
    animation.cancel();
  }
};
