export const page = globalThis;
export const getImpl = (name, thing) => thing[name];
export const setImpl = (name, value, thing) => void (thing[name] = value);
export const callImpl = (name, values, thing) => thing[name](...values);
