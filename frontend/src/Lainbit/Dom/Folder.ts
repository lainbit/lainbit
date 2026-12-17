type Access = "granted" | "denied" | "prompt";

type Permissive = FileSystemDirectoryHandle & {
  queryPermission(options: { mode: "readwrite" }): Promise<Access>;
  requestPermission(options: { mode: "readwrite" }): Promise<Access>;
};

type Picker = {
  showDirectoryPicker(options: {
    id: string;
    mode: "readwrite";
  }): Promise<FileSystemDirectoryHandle>;
};

const readwrite = { mode: "readwrite" } as const;
const database = "lainbit-folder";
const shelf = "handles";
const spot = "folder";

const opened = (): Promise<IDBDatabase> =>
  new Promise((resolve, reject) => {
    const request = indexedDB.open(database, 1);
    request.onupgradeneeded = () => {
      request.result.createObjectStore(shelf);
    };
    request.onsuccess = () => resolve(request.result);
    request.onerror = () => reject(request.error);
  });

const stored = async <T>(
  kind: IDBTransactionMode,
  action: (store: IDBObjectStore) => IDBRequest<T>,
): Promise<T> => {
  const base = await opened();
  try {
    return await new Promise<T>((resolve, reject) => {
      const request = action(base.transaction(shelf, kind).objectStore(shelf));
      request.onsuccess = () => resolve(request.result);
      request.onerror = () => reject(request.error);
    });
  } finally {
    base.close();
  }
};

const isMissing = (problem: unknown): boolean =>
  problem instanceof DOMException &&
  (problem.name === "NotFoundError" || problem.name === "AbortError");

const steps = (path: string): { folders: string[]; file: string } => {
  const parts = path.split("/").filter((part) => part !== "");
  const file = parts.pop() ?? path;
  return { folders: parts, file };
};

const descend = async (
  root: FileSystemDirectoryHandle,
  folders: string[],
  create: boolean,
): Promise<FileSystemDirectoryHandle> => {
  let here = root;
  for (const name of folders) {
    here = await here.getDirectoryHandle(name, { create });
  }
  return here;
};

export const isSupported = (): boolean => "showDirectoryPicker" in window;

export const name = (folder: FileSystemDirectoryHandle): string => folder.name;

export const pickImpl = async (): Promise<FileSystemDirectoryHandle | null> => {
  try {
    const folder = await (window as unknown as Picker).showDirectoryPicker({
      id: "lainbit",
      mode: "readwrite",
    });
    await stored("readwrite", (store) => store.put(folder, spot));
    return folder;
  } catch (problem) {
    if (isMissing(problem)) {
      return null;
    }
    throw problem;
  }
};

export const savedImpl = async (): Promise<FileSystemDirectoryHandle | null> => {
  const found: unknown = await stored("readonly", (store) => store.get(spot));
  return found instanceof FileSystemDirectoryHandle ? found : null;
};

export const forgetImpl = async (): Promise<void> => {
  await stored("readwrite", (store) => store.delete(spot));
};

export const accessImpl = (folder: FileSystemDirectoryHandle) => (): Promise<Access> =>
  (folder as Permissive).queryPermission(readwrite);

export const askImpl = (folder: FileSystemDirectoryHandle) => async (): Promise<boolean> =>
  (await (folder as Permissive).requestPermission(readwrite)) === "granted";

export const writeImpl =
  (folder: FileSystemDirectoryHandle) =>
  (path: string) =>
  (text: string) =>
  async (): Promise<void> => {
    const { folders, file } = steps(path);
    const here = await descend(folder, folders, true);
    const handle = await here.getFileHandle(file, { create: true });
    const stream = await handle.createWritable();
    await stream.write(text);
    await stream.close();
  };

export const removeImpl =
  (folder: FileSystemDirectoryHandle) => (path: string) => async (): Promise<void> => {
    const { folders, file } = steps(path);
    try {
      const here = await descend(folder, folders, false);
      await here.removeEntry(file);
    } catch (problem) {
      if (!isMissing(problem)) {
        throw problem;
      }
    }
  };
