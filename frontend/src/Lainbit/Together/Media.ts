export type Outgoing = { voice: MediaStream | null; screen: MediaStream | null };

type Recorder = {
  recorder: MediaRecorder;
  context: AudioContext;
  mixer: MediaStreamAudioDestinationNode;
  mixed: Set<string>;
  saved: Promise<Blob>;
  guard: (event: BeforeUnloadEvent) => void;
};

const formats = [
  "video/webm;codecs=vp9,opus",
  "video/webm;codecs=vp8,opus",
  "video/webm",
  "video/mp4",
];

const voices = ["audio/webm;codecs=opus", "audio/webm", "audio/mp4"];

export const canCapture = typeof navigator.mediaDevices?.getDisplayMedia === "function";

export const canRecord = typeof globalThis.MediaRecorder === "function";

export const askVoiceImpl = (): Promise<MediaStream> =>
  navigator.mediaDevices.getUserMedia({
    audio: { echoCancellation: true, noiseSuppression: true, autoGainControl: true },
  });

export const askScreenImpl = async (): Promise<MediaStream> => {
  const options = {
    video: { frameRate: { max: 15 } },
    audio: true,
    selfBrowserSurface: "exclude",
    systemAudio: "exclude",
  };
  const stream = await navigator.mediaDevices.getDisplayMedia(options);

  for (const track of stream.getVideoTracks()) {
    track.contentHint = "detail";
  }

  return stream;
};

export const stop = (stream: MediaStream) => (): void => {
  for (const track of stream.getTracks()) {
    track.stop();
  }
};

export const onEnded = (stream: MediaStream) => (effect: () => void) => (): void => {
  for (const track of stream.getTracks().slice(0, 1)) {
    track.addEventListener("ended", () => effect());
  }
};

export const pictureOf = (stream: MediaStream): MediaStream =>
  new MediaStream(stream.getVideoTracks());

export const play = (stream: MediaStream) => (): (() => void) => {
  const audio = new Audio();
  const start = () => {
    audio.play().then(
      () => removeEventListener("pointerdown", start),
      () => undefined,
    );
  };

  audio.srcObject = stream;
  addEventListener("pointerdown", start);
  start();

  return () => {
    removeEventListener("pointerdown", start);
    audio.pause();
    audio.srcObject = null;
  };
};

export const attach = (stream: MediaStream) => (node: Node) => (): void => {
  if (node instanceof HTMLVideoElement && node.srcObject !== stream) {
    node.srcObject = stream;
    node.play().catch(() => undefined);
  }
};

export const enlarge = (node: Node) => (): void => {
  if (node instanceof HTMLVideoElement) {
    if ("requestFullscreen" in node) {
      node.requestFullscreen().catch(() => undefined);
    } else {
      (node as { webkitEnterFullscreen?: () => void }).webkitEnterFullscreen?.();
    }
  }
};

export const mix =
  (streams: MediaStream[]) =>
  ({ context, mixer, mixed }: Recorder) =>
  (): void => {
    for (const track of streams.flatMap((stream) => stream.getAudioTracks())) {
      if (!mixed.has(track.id) && track.readyState === "live") {
        mixed.add(track.id);
        context.createMediaStreamSource(new MediaStream([track])).connect(mixer);
      }
    }
  };

export const record = (pictures: MediaStream[]) => (streams: MediaStream[]) => (): Recorder => {
  const context = new AudioContext();
  const mixer = context.createMediaStreamDestination();
  const frames = pictures.flatMap((stream) => stream.getVideoTracks()).slice(0, 1);
  const wanted = frames.length > 0 ? formats : voices;
  const mimeType = wanted.find((format) => MediaRecorder.isTypeSupported(format));
  const recorder = new MediaRecorder(
    new MediaStream([...frames, ...mixer.stream.getAudioTracks()]),
    mimeType ? { mimeType } : {},
  );
  const parts: Blob[] = [];
  const saved = new Promise<Blob>((resolve) => {
    recorder.addEventListener("stop", () =>
      resolve(new Blob(parts, { type: recorder.mimeType.split(";")[0] })),
    );
  });
  const guard = (event: BeforeUnloadEvent) => event.preventDefault();
  const made = { recorder, context, mixer, mixed: new Set<string>(), saved, guard };

  recorder.addEventListener("dataavailable", ({ data }) => {
    if (data.size > 0) {
      parts.push(data);
    }
  });
  addEventListener("beforeunload", guard);
  context.resume().catch(() => undefined);
  mix(streams)(made)();
  recorder.start(1000);

  return made;
};

export const finishImpl =
  ({ recorder, context, saved, guard }: Recorder) =>
  async (): Promise<Blob> => {
    removeEventListener("beforeunload", guard);

    if (recorder.state !== "inactive") {
      recorder.stop();
    }

    const blob = await saved;

    await context.close();

    return blob;
  };
