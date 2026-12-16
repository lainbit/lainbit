export const send = (worker: Worker) => (message: object) => (): void =>
  worker.postMessage(message);

export const onFailure = (worker: Worker) => (effect: () => void) => (): void => {
  worker.onerror = (event) => {
    event.preventDefault();
    effect();
  };
};
