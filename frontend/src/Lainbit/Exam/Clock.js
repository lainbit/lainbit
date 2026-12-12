const KEY = "lainbit.clock";
const listeners = new Set();
let timer = 0;

const read = () => {
  try {
    return JSON.parse(localStorage.getItem(KEY));
  } catch {
    return null;
  }
};

const leftOf = (clock) => (clock.until === null ? clock.left : Math.max(0, Math.ceil((clock.until - Date.now()) / 1000)));

const view = () => {
  const clock = read();
  if (clock === null) return null;
  const left = leftOf(clock);
  return { label: clock.label, href: clock.href, left, total: clock.total, running: clock.until !== null && left > 0 };
};

const chime = () => {
  try {
    const sound = new AudioContext();
    [523.25, 659.25, 783.99].forEach((pitch, index) => {
      const note = sound.createOscillator();
      const volume = sound.createGain();
      const start = sound.currentTime + index * 0.22;
      note.frequency.value = pitch;
      volume.gain.setValueAtTime(0.0001, start);
      volume.gain.exponentialRampToValueAtTime(0.16, start + 0.03);
      volume.gain.exponentialRampToValueAtTime(0.0001, start + 1.1);
      note.connect(volume).connect(sound.destination);
      note.start(start);
      note.stop(start + 1.2);
    });
    setTimeout(() => sound.close(), 2500);
  } catch {
    return;
  }
};

const tell = () => {
  for (const listener of listeners) listener();
};

const beat = () => {
  clearInterval(timer);
  if (!view()?.running) return;
  timer = setInterval(() => {
    const clock = read();
    if (clock !== null && clock.until !== null && leftOf(clock) === 0) {
      write({ ...clock, left: 0, until: null });
      chime();
    } else {
      tell();
    }
  }, 1000);
};

const write = (clock) => {
  if (clock === null) localStorage.removeItem(KEY);
  else localStorage.setItem(KEY, JSON.stringify(clock));
  beat();
  tell();
};

export const currentImpl = view;

export const start = (label) => (href) => (minutes) => () => {
  const total = minutes * 60;
  write({ label, href, total, left: total, until: Date.now() + total * 1000 });
};

export const toggle = () => {
  const clock = read();
  if (clock === null) return;
  const left = leftOf(clock);
  write(clock.until === null ? { ...clock, until: Date.now() + left * 1000 } : { ...clock, left, until: null });
};

export const stop = () => write(null);

export const listen = (effect) => () => {
  listeners.add(effect);
  beat();
  return () => listeners.delete(effect);
};
