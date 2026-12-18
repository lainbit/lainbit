type Wire = { connection: RTCPeerConnection; channel: RTCDataChannel };

type Handlers = {
  onOpen: () => void;
  onText: (text: string) => () => void;
  onClose: () => void;
};

const patience = 4000;

const gathered = (connection: RTCPeerConnection): Promise<string> =>
  new Promise((resolve) => {
    const finish = () => {
      clearTimeout(timer);
      resolve(connection.localDescription?.sdp ?? "");
    };

    const timer = setTimeout(finish, patience);

    connection.addEventListener("icegatheringstatechange", () => {
      if (connection.iceGatheringState === "complete") {
        finish();
      }
    });

    if (connection.iceGatheringState === "complete") {
      finish();
    }
  });

export const isSupported = typeof globalThis.RTCPeerConnection === "function";

export const create = (servers: string[]) => (handlers: Handlers) => (): Wire => {
  const connection = new RTCPeerConnection({ iceServers: [{ urls: servers }] });
  const channel = connection.createDataChannel("lainbit", { negotiated: true, id: 0 });

  channel.addEventListener("open", () => handlers.onOpen());
  channel.addEventListener("close", () => handlers.onClose());
  channel.addEventListener("message", (event: MessageEvent) => {
    if (typeof event.data === "string") {
      handlers.onText(event.data)();
    }
  });
  connection.addEventListener("connectionstatechange", () => {
    if (connection.connectionState === "failed") {
      handlers.onClose();
    }
  });

  return { connection, channel };
};

export const offerImpl =
  ({ connection }: Wire) =>
  async (): Promise<string> => {
    await connection.setLocalDescription(await connection.createOffer());
    return gathered(connection);
  };

export const answerImpl =
  (sdp: string) =>
  ({ connection }: Wire) =>
  async (): Promise<string> => {
    await connection.setRemoteDescription({ type: "offer", sdp });
    await connection.setLocalDescription(await connection.createAnswer());
    return gathered(connection);
  };

export const acceptImpl =
  (sdp: string) =>
  ({ connection }: Wire) =>
  (): Promise<void> =>
    connection.setRemoteDescription({ type: "answer", sdp });

export const send =
  (text: string) =>
  ({ channel }: Wire) =>
  (): void => {
    if (channel.readyState === "open") {
      channel.send(text);
    }
  };

export const close =
  ({ connection }: Wire) =>
  (): void =>
    connection.close();
