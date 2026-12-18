type Recording = { stop: () => void; sound: Promise<Blob> };

export const isSupported = (): boolean =>
  "MediaRecorder" in window && navigator.mediaDevices !== undefined;

export const openImpl = async (): Promise<Recording> => {
  const stream = await navigator.mediaDevices.getUserMedia({ audio: true });
  const recorder = new MediaRecorder(stream, { audioBitsPerSecond: 48000 });
  const pieces: Blob[] = [];

  const sound = new Promise<Blob>((resolve) => {
    recorder.ondataavailable = ({ data }) => pieces.push(data);
    recorder.onstop = () => {
      stream.getTracks().forEach((track) => track.stop());
      resolve(new Blob(pieces, { type: recorder.mimeType }));
    };
  });

  recorder.start();

  return {
    sound,
    stop: () => {
      if (recorder.state !== "inactive") {
        recorder.stop();
      }
    },
  };
};

export const stop = (recording: Recording) => (): void => recording.stop();

export const finishedImpl = (recording: Recording) => (): Promise<Blob> => recording.sound;
