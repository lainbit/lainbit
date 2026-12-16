type State = { readonly state: unique symbol };

type LuaString = Uint8Array;

type Fengari = {
  lua: {
    LUA_OK: number;
    LUA_MULTRET: number;
    lua_pop: (state: State, amount: number) => void;
    lua_gettop: (state: State) => number;
    lua_settop: (state: State, at: number) => void;
    lua_pcall: (state: State, args: number, results: number, handler: number) => number;
    lua_pushjsfunction: (state: State, effect: (state: State) => number) => void;
    lua_setglobal: (state: State, name: LuaString) => void;
    lua_close: (state: State) => void;
  };
  lauxlib: {
    luaL_newstate: () => State;
    luaL_tolstring: (state: State, at: number) => LuaString;
    luaL_loadbuffer: (state: State, code: LuaString, size: null, name: LuaString) => number;
  };
  lualib: { luaL_openlibs: (state: State) => void };
  to_luastring: (text: string) => LuaString;
  to_jsstring: (text: LuaString) => string;
};

declare function importScripts(...urls: string[]): void;

export const prepareImpl = (source: string) => (): Fengari => {
  const scope = self as unknown as { window: unknown; fengari: Fengari };
  scope.window = self;
  importScripts(source);
  return scope.fengari;
};

export const okOf = (engine: Fengari): number => engine.lua.LUA_OK;

export const height = (engine: Fengari) => (state: State) => (): number =>
  engine.lua.lua_gettop(state);

export const pop = (engine: Fengari) => (state: State) => (amount: number) => (): void =>
  engine.lua.lua_pop(state, amount);

export const settle = (engine: Fengari) => (state: State) => (at: number) => (): void =>
  engine.lua.lua_settop(state, at);

export const textAt = (engine: Fengari) => (state: State) => (at: number) => (): string => {
  const shown = engine.lauxlib.luaL_tolstring(state, at);
  engine.lua.lua_pop(state, 1);
  return engine.to_jsstring(shown);
};

export const fresh =
  (engine: Fengari) => (printed: (parts: string[]) => () => void) => (): State => {
    const state = engine.lauxlib.luaL_newstate();
    engine.lualib.luaL_openlibs(state);

    engine.lua.lua_pushjsfunction(state, (inner) => {
      const count = engine.lua.lua_gettop(inner);
      const parts: string[] = [];

      for (let at = 1; at <= count; at += 1) {
        parts.push(textAt(engine)(inner)(at)());
      }

      printed(parts)();
      return 0;
    });

    engine.lua.lua_setglobal(state, engine.to_luastring("print"));
    return state;
  };

export const load = (engine: Fengari) => (state: State) => (code: string) => (): number =>
  engine.lauxlib.luaL_loadbuffer(
    state,
    engine.to_luastring(code),
    null,
    engine.to_luastring("=cell"),
  );

export const call = (engine: Fengari) => (state: State) => (): number =>
  engine.lua.lua_pcall(state, 0, engine.lua.LUA_MULTRET, 0);

export const close = (engine: Fengari) => (state: State) => (): void => engine.lua.lua_close(state);
