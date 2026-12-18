type Handlers = {
  onOpen: () => void;
  onText: (text: string) => () => void;
  onClose: () => void;
};

export const open = (address: string) => (handlers: Handlers) => (): WebSocket => {
  const socket = new WebSocket(address);

  socket.addEventListener("open", () => handlers.onOpen());
  socket.addEventListener("close", () => handlers.onClose());
  socket.addEventListener("message", (event: MessageEvent) => {
    if (typeof event.data === "string") {
      handlers.onText(event.data)();
    }
  });

  return socket;
};

export const send = (text: string) => (socket: WebSocket) => (): void => {
  if (socket.readyState === WebSocket.OPEN) {
    socket.send(text);
  }
};

export const close = (socket: WebSocket) => (): void => socket.close();
