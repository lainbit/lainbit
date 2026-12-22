import type { Outgoing } from "./Media.ts";

type Wire = {
  connection: RTCPeerConnection;
  channel: RTCDataChannel;
  lanes: RTCRtpTransceiver[];
  outgoing: Outgoing;
  isCaller: boolean;
  awaited: RTCIceCandidateType;
};

type Incoming = {
  voice: MediaStream;
  sound: MediaStream;
  picture: MediaStream;
  camera: MediaStream;
};

type Relay = { urls: string[]; username: string; credential: string };

type Handlers = {
  onOpen: () => void;
  onText: (text: string) => () => void;
  onMedia: (incoming: Incoming) => () => void;
  onClose: () => void;
};

const patience = 2500;

const grace = 120;

const gathered = ({ connection, awaited }: Wire): Promise<string> =>
  new Promise((resolve) => {
    let last: ReturnType<typeof setTimeout> | undefined;

    const finish = () => {
      clearTimeout(timer);
      clearTimeout(last);
      resolve(connection.localDescription?.sdp ?? "");
    };

    const timer = setTimeout(finish, patience);

    connection.addEventListener("icecandidate", ({ candidate }) => {
      if (candidate?.type === awaited) {
        last ??= setTimeout(finish, grace);
      }
    });
    connection.addEventListener("icegatheringstatechange", () => {
      if (connection.iceGatheringState === "complete") {
        finish();
      }
    });

    if (connection.iceGatheringState === "complete") {
      finish();
    }
  });

type Quality = { tallest: number; maxBitrate: number; maxFramerate: number };

const sharp: Quality = { tallest: 900, maxBitrate: 1_200_000, maxFramerate: 8 };

const smooth: Quality = { tallest: 360, maxBitrate: 300_000, maxFramerate: 20 };

const tune = async (
  { sender }: RTCRtpTransceiver,
  { tallest, maxBitrate, maxFramerate }: Quality,
): Promise<void> => {
  const settings = sender.getParameters();

  for (const encoding of settings.encodings) {
    encoding.maxBitrate = maxBitrate;
    encoding.maxFramerate = maxFramerate;
    encoding.scaleResolutionDownBy = Math.max(
      1,
      (sender.track?.getSettings().height ?? tallest) / tallest,
    );
  }

  await sender.setParameters(settings);
};

const load = async ({ lanes, outgoing }: Wire): Promise<void> => {
  const { voice, screen, camera } = outgoing;
  const tracks = [
    voice?.getAudioTracks()[0],
    screen?.getVideoTracks()[0],
    screen?.getAudioTracks()[0],
    camera?.getVideoTracks()[0],
  ];

  await Promise.all(lanes.map(({ sender }, index) => sender.replaceTrack(tracks[index] ?? null)));

  const [, picture, , face] = lanes;

  if (screen && picture) {
    await tune(picture, sharp);
  }

  if (camera && face) {
    await tune(face, smooth);
  }
};

const openLanes = (wire: Wire, signal: RTCDataChannel, handlers: Handlers): void => {
  const { connection } = wire;

  const tell = async () => {
    await connection.setLocalDescription();
    signal.send(JSON.stringify(connection.localDescription));
  };

  const ready = (lanes: RTCRtpTransceiver[]) => {
    const [voice, picture, sound, face] = lanes;

    if (voice && picture && sound) {
      wire.lanes = lanes;
      load(wire).catch(() => undefined);
      handlers.onMedia({
        voice: new MediaStream([voice.receiver.track]),
        picture: new MediaStream([picture.receiver.track]),
        sound: new MediaStream([sound.receiver.track]),
        camera: new MediaStream(face ? [face.receiver.track] : []),
      })();
    }
  };

  const call = async () => {
    for (const kind of ["audio", "video", "audio", "video"]) {
      connection.addTransceiver(kind, { direction: "sendrecv" });
    }

    await tell();
  };

  const hear = async (description: RTCSessionDescriptionInit) => {
    await connection.setRemoteDescription(description);

    const lanes = connection.getTransceivers();

    if (!wire.isCaller) {
      for (const lane of lanes) {
        lane.direction = "sendrecv";
      }

      await tell();
    }

    ready(lanes);
  };

  signal.addEventListener("open", () => {
    if (wire.isCaller) {
      call().catch(() => undefined);
    }
  });
  signal.addEventListener("message", (event: MessageEvent) => {
    if (typeof event.data === "string") {
      hear(JSON.parse(event.data)).catch(() => undefined);
    }
  });
};

export const isSupported = typeof globalThis.RTCPeerConnection === "function";

export const create =
  (finders: string[]) => (relays: Relay[]) => (handlers: Handlers) => (): Wire => {
    const connection = new RTCPeerConnection({ iceServers: [{ urls: finders }, ...relays] });
    const channel = connection.createDataChannel("lainbit", { negotiated: true, id: 0 });
    const signal = connection.createDataChannel("lanes", { negotiated: true, id: 1 });
    const wire: Wire = {
      connection,
      channel,
      lanes: [],
      outgoing: { voice: null, screen: null, camera: null },
      isCaller: false,
      awaited: relays.length > 0 ? "relay" : "srflx",
    };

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

    openLanes(wire, signal, handlers);

    return wire;
  };

const printOf = (description: RTCSessionDescription | null): string | null => {
  const lines = description?.sdp.match(/^a=fingerprint:.+$/gim) ?? [];
  const [only, ...rest] = new Set(lines.map((line) => line.trim().toLowerCase()));

  return only && rest.length === 0 && only.startsWith("a=fingerprint:sha-256 ") ? only : null;
};

export const printsImpl =
  ({ connection }: Wire) =>
  (): { mine: string; theirs: string } | null => {
    const mine = printOf(connection.currentLocalDescription);
    const theirs = printOf(connection.currentRemoteDescription);

    return mine && theirs ? { mine, theirs } : null;
  };

export const offerImpl = (wire: Wire) => async (): Promise<string> => {
  const { connection } = wire;

  wire.isCaller = true;
  await connection.setLocalDescription(await connection.createOffer());
  return gathered(wire);
};

export const answerImpl = (sdp: string) => (wire: Wire) => async (): Promise<string> => {
  const { connection } = wire;

  await connection.setRemoteDescription({ type: "offer", sdp });
  await connection.setLocalDescription(await connection.createAnswer());
  return gathered(wire);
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

export const feed = (outgoing: Outgoing) => (wire: Wire) => (): void => {
  wire.outgoing = outgoing;
  load(wire).catch(() => undefined);
};

export const close =
  ({ connection }: Wire) =>
  (): void =>
    connection.close();
