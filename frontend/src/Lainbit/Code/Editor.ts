import type { Extension, SelectionRange } from "@codemirror/state";
import type { DecorationSet, EditorView, KeyBinding, ViewUpdate } from "@codemirror/view";

type Effect<T> = () => T;

type Setup = {
  language: string;
  code: string;
  label: string;
  hint: string;
  phrases: Record<string, string>;
  occurrences: (needle: string) => (text: string) => number[];
  onChange: (text: string) => Effect<void>;
  onLeaveUp: Effect<void>;
  onLeaveDown: Effect<void>;
  onRemove: Effect<void>;
  onEscape: Effect<void>;
  onRun: Effect<boolean>;
  onRunAlone: Effect<boolean>;
};

type Handle = {
  destroy: Effect<void>;
  focus: (atEnd: boolean) => Effect<void>;
  sync: (code: string) => Effect<void>;
  mark: (line: number) => Effect<void>;
  goTo: (line: number) => Effect<void>;
};

type Mount = (parent: Node, setup: Setup) => Handle;

export const grammarNames: string[] = [
  "haskell",
  "bash",
  "c",
  "cpp",
  "javascript",
  "typescript",
  "python",
  "lua",
  "rust",
  "sql",
];

const build = async (): Promise<Mount> => {
  const { closeBrackets, closeBracketsKeymap } = await import("@codemirror/autocomplete");
  const { defaultKeymap, history, historyKeymap, indentWithTab, selectLine } =
    await import("@codemirror/commands");
  const { cpp } = await import("@codemirror/lang-cpp");
  const { javascript } = await import("@codemirror/lang-javascript");
  const { python } = await import("@codemirror/lang-python");
  const { rust } = await import("@codemirror/lang-rust");
  const { sql } = await import("@codemirror/lang-sql");
  const { HighlightStyle, StreamLanguage, bracketMatching, indentOnInput, syntaxHighlighting } =
    await import("@codemirror/language");
  const { haskell } = await import("@codemirror/legacy-modes/mode/haskell");
  const { lua } = await import("@codemirror/legacy-modes/mode/lua");
  const { shell } = await import("@codemirror/legacy-modes/mode/shell");
  const { closeSearchPanel, openSearchPanel, search, searchKeymap, searchPanelOpen } =
    await import("@codemirror/search");
  const { Annotation, EditorSelection, EditorState, StateEffect, StateField } =
    await import("@codemirror/state");
  const {
    Decoration,
    EditorView,
    ViewPlugin,
    drawSelection,
    dropCursor,
    highlightActiveLine,
    highlightActiveLineGutter,
    highlightSpecialChars,
    keymap,
    lineNumbers,
    placeholder,
    rectangularSelection,
  } = await import("@codemirror/view");
  const { tags } = await import("@lezer/highlight");

  const grammars: Record<string, () => Extension> = {
    haskell: () => StreamLanguage.define(haskell),
    bash: () => StreamLanguage.define(shell),
    c: () => cpp(),
    cpp: () => cpp(),
    javascript: () => javascript({ typescript: false }),
    typescript: () => javascript({ typescript: true }),
    python: () => python(),
    lua: () => StreamLanguage.define(lua),
    rust: () => rust(),
    sql: () => sql(),
  };

  const colors = HighlightStyle.define([
    { tag: [tags.keyword, tags.operatorKeyword, tags.modifier], color: "var(--code-keyword)" },
    { tag: [tags.typeName, tags.className, tags.namespace], color: "var(--code-type)" },
    { tag: [tags.string, tags.character, tags.regexp], color: "var(--code-string)" },
    { tag: [tags.number, tags.bool, tags.atom], color: "var(--code-number)" },
    {
      tag: [tags.function(tags.variableName), tags.definition(tags.variableName)],
      color: "var(--code-function)",
    },
    { tag: tags.comment, color: "var(--muted)", fontStyle: "italic" },
  ]);

  const problem = StateEffect.define<DecorationSet>();

  const problemField = StateField.define<DecorationSet>({
    create: () => Decoration.none,
    update: (marks, transaction) =>
      transaction.effects.reduce(
        (current, effect) => (effect.is(problem) ? effect.value : current),
        transaction.docChanged ? Decoration.none : marks,
      ),
    provide: (field) => EditorView.decorations.from(field),
  });

  const fromOutside = Annotation.define<boolean>();

  const markProblem = (view: EditorView, line: number): void => {
    const doc = view.state.doc;
    const marks =
      line > 0 && line <= doc.lines
        ? Decoration.set([Decoration.line({ class: "cm-problem-line" }).range(doc.line(line).from)])
        : Decoration.none;

    view.dispatch({ effects: problem.of(marks) });
  };

  const openReplace = (view: EditorView): boolean => {
    openSearchPanel(view);
    const field = view.dom.querySelector<HTMLInputElement>(".cm-search [name=replace]");
    field?.focus();
    field?.select();
    return true;
  };

  const span = (range: SelectionRange) => ({ from: range.from, to: range.to });

  const wordOrSelection = (view: EditorView) => {
    const main = view.state.selection.main;

    if (!main.empty) {
      return span(main);
    }

    const word = view.state.wordAt(main.head);
    return word ? span(word) : null;
  };

  const nextOccurrence =
    (occurrences: Setup["occurrences"]) =>
    (view: EditorView): boolean => {
      const { state } = view;
      const main = state.selection.main;

      if (main.empty) {
        const picked = wordOrSelection(view);

        if (!picked) {
          return false;
        }

        view.dispatch({ selection: { anchor: picked.from, head: picked.to } });
        return true;
      }

      const needle = state.doc.sliceString(main.from, main.to);
      const taken = (at: number) => state.selection.ranges.some((range) => range.from === at);
      const found = occurrences(needle)(state.doc.toString()).filter((at) => !taken(at));
      const at = found.find((spot) => spot >= main.to) ?? found[0];

      if (at !== undefined) {
        view.dispatch({
          selection: state.selection.addRange(EditorSelection.range(at, at + needle.length)),
          effects: EditorView.scrollIntoView(at),
        });
      }

      return true;
    };

  const allOccurrences =
    (occurrences: Setup["occurrences"]) =>
    (view: EditorView): boolean => {
      const picked = wordOrSelection(view);

      if (!picked) {
        return false;
      }

      const needle = view.state.doc.sliceString(picked.from, picked.to);
      const spots = occurrences(needle)(view.state.doc.toString());
      const ranges = spots.map((at) => EditorSelection.range(at, at + needle.length));
      const main = Math.max(0, spots.indexOf(picked.from));

      view.dispatch({ selection: EditorSelection.create(ranges, main) });
      return true;
    };

  const matchesIn = (occurrences: Setup["occurrences"], view: EditorView): DecorationSet => {
    const { from, to } = view.state.selection.main;
    const needle = view.state.doc.sliceString(from, to);
    const worth = to > from && to - from <= 200 && !needle.includes("\n") && needle.trim() !== "";
    const spots = worth
      ? occurrences(needle)(view.state.doc.toString()).filter((at) => at !== from)
      : [];

    if (spots.length === 0) {
      return Decoration.none;
    }

    const mark = Decoration.mark({ class: "cm-selectionMatch" });
    return Decoration.set(spots.map((at) => mark.range(at, at + needle.length)));
  };

  const matches = (occurrences: Setup["occurrences"]) =>
    ViewPlugin.define(
      (view) => {
        const plugin = {
          decorations: matchesIn(occurrences, view),
          update: (update: ViewUpdate) => {
            if (update.docChanged || update.selectionSet) {
              plugin.decorations = matchesIn(occurrences, update.view);
            }
          },
        };

        return plugin;
      },
      { decorations: (plugin) => plugin.decorations },
    );

  const leave =
    (isAtEdge: (lines: number, line: number) => boolean, effect: Effect<void>) =>
    (view: EditorView): boolean => {
      const main = view.state.selection.main;
      const doc = view.state.doc;

      if (main.empty && isAtEdge(doc.lines, doc.lineAt(main.head).number)) {
        effect();
        return true;
      }

      return false;
    };

  const tell = (onChange: Setup["onChange"]) => (update: ViewUpdate) => {
    const outside = update.transactions.some((transaction) => transaction.annotation(fromOutside));

    if (update.docChanged && !outside) {
      onChange(update.state.doc.toString())();
    }
  };

  const ownKeys = (setup: Setup): KeyBinding[] => [
    { key: "ArrowUp", run: leave((_, line) => line === 1, setup.onLeaveUp) },
    { key: "ArrowDown", run: leave((lines, line) => line === lines, setup.onLeaveDown) },
    {
      key: "Escape",
      run: (view) => {
        if (searchPanelOpen(view.state)) {
          return closeSearchPanel(view);
        }

        if (view.state.selection.ranges.length > 1) {
          return false;
        }

        setup.onEscape();
        return true;
      },
    },
    { key: "Mod-d", run: nextOccurrence(setup.occurrences) },
    { key: "Mod-Shift-l", run: allOccurrences(setup.occurrences) },
    { key: "Mod-h", run: openReplace },
    { key: "Mod-l", run: selectLine },
    { key: "Shift-Enter", run: () => setup.onRun() },
    { key: "Mod-Shift-Enter", run: () => setup.onRunAlone() },
    {
      key: "Mod-Enter",
      run: () => {
        setup.onLeaveDown();
        return true;
      },
    },
    {
      key: "Backspace",
      run: (view) => {
        if (view.state.doc.length > 0) {
          return false;
        }

        setup.onRemove();
        return true;
      },
    },
  ];

  const mount = (parent: Node, setup: Setup): Handle => {
    const grammar = grammars[setup.language];

    const extensions: Extension[] = [
      keymap.of([
        ...ownKeys(setup),
        ...searchKeymap,
        ...closeBracketsKeymap,
        ...defaultKeymap,
        ...historyKeymap,
        indentWithTab,
      ]),
      lineNumbers(),
      highlightActiveLineGutter(),
      highlightSpecialChars(),
      history(),
      drawSelection(),
      dropCursor(),
      indentOnInput(),
      bracketMatching(),
      closeBrackets(),
      highlightActiveLine(),
      syntaxHighlighting(colors),
      search({ top: true }),
      EditorState.phrases.of(setup.phrases),
      EditorState.allowMultipleSelections.of(true),
      EditorView.clickAddsSelectionRange.of((event) => event.altKey),
      rectangularSelection({ eventFilter: (event) => event.altKey && event.shiftKey }),
      matches(setup.occurrences),
      EditorView.contentAttributes.of({ "aria-label": setup.label }),
      EditorView.updateListener.of(tell(setup.onChange)),
      problemField,
      ...(setup.hint === "" ? [] : [placeholder(setup.hint)]),
      ...(grammar ? [grammar()] : []),
    ];

    const view = new EditorView({
      parent: parent as Element,
      state: EditorState.create({ doc: setup.code, extensions }),
    });

    return {
      destroy: () => view.destroy(),
      focus: (atEnd) => () => {
        if (!view.hasFocus) {
          view.dispatch({ selection: { anchor: atEnd ? view.state.doc.length : 0 } });
          view.focus();
        }
      },
      sync: (code) => () => {
        if (view.state.doc.toString() !== code) {
          view.dispatch({
            changes: { from: 0, to: view.state.doc.length, insert: code },
            annotations: fromOutside.of(true),
          });
        }
      },
      mark: (line) => () => markProblem(view, line),
      goTo: (line) => () => {
        const doc = view.state.doc;

        if (line > 0 && line <= doc.lines) {
          const target = doc.line(line);
          view.dispatch({
            selection: { anchor: target.to },
            effects: EditorView.scrollIntoView(target.from, { y: "center" }),
          });
          view.focus();
        }
      },
    };
  };

  return mount;
};

let built: Promise<Mount> | null = null;

export const mountImpl = (parent: Node) => (setup: Setup) => (): Handle => {
  let handle: Handle | null = null;
  let gone = false;
  let code = setup.code;
  let waiting: Array<(ready: Handle) => void> = [];
  const shelf = document.createElement("pre");
  shelf.className = "code-loading";
  shelf.textContent = code;
  parent.appendChild(shelf);

  built ??= build();
  void built.then((mount) => {
    if (gone) {
      return;
    }

    shelf.remove();
    const ready = mount(parent, { ...setup, code });
    handle = ready;
    waiting.forEach((action) => action(ready));
    waiting = [];
  });

  const later = (action: (ready: Handle) => void): void => {
    if (handle) {
      action(handle);
    } else {
      waiting.push(action);
    }
  };

  return {
    destroy: () => {
      gone = true;
      shelf.remove();
      handle?.destroy();
    },
    focus: (atEnd) => () => later((ready) => ready.focus(atEnd)()),
    sync: (next) => () => {
      code = next;
      shelf.textContent = next;
      handle?.sync(next)();
    },
    mark: (line) => () => later((ready) => ready.mark(line)()),
    goTo: (line) => () => later((ready) => ready.goTo(line)()),
  };
};
