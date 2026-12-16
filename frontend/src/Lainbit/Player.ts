export const isActivated = (): boolean => navigator.userActivation?.isActive ?? false;

export const onMessageFrom =
  (origin: string) =>
  (frame: HTMLIFrameElement) =>
  (effect: (data: string) => () => void) =>
  (): (() => void) => {
    const listener = (event: MessageEvent) => {
      if (
        event.origin === origin &&
        event.source === frame.contentWindow &&
        typeof event.data === "string"
      ) {
        effect(event.data)();
      }
    };

    window.addEventListener("message", listener);

    return () => window.removeEventListener("message", listener);
  };

export const postTo =
  (origin: string) => (frame: HTMLIFrameElement) => (message: string) => (): void => {
    frame.contentWindow?.postMessage(message, origin);
  };
