import { closeBrackets, closeBracketsKeymap } from "@codemirror/autocomplete";
import { defaultKeymap, history, historyKeymap, indentWithTab } from "@codemirror/commands";
import { cpp } from "@codemirror/lang-cpp";
import { javascript } from "@codemirror/lang-javascript";
import { python } from "@codemirror/lang-python";
import { rust } from "@codemirror/lang-rust";
import { sql } from "@codemirror/lang-sql";
import { HighlightStyle, StreamLanguage, bracketMatching, indentOnInput, syntaxHighlighting } from "@codemirror/language";
import { haskell } from "@codemirror/legacy-modes/mode/haskell";
import { shell } from "@codemirror/legacy-modes/mode/shell";
import { Annotation, EditorState } from "@codemirror/state";
import { EditorView, drawSelection, highlightActiveLine, keymap, lineNumbers } from "@codemirror/view";
import { tags } from "@lezer/highlight";

const grammars = {
  haskell: () => StreamLanguage.define(haskell),
  bash: () => StreamLanguage.define(shell),
  c: cpp,
  cpp,
  javascript,
  typescript: () => javascript({ typescript: true }),
  python,
  rust,
  sql,
};

export const languages = ["texto", ...Object.keys(grammars)];

const colors = HighlightStyle.define([
  { tag: [tags.keyword, tags.operatorKeyword, tags.modifier], color: "var(--code-keyword)" },
  { tag: [tags.typeName, tags.className, tags.namespace], color: "var(--code-type)" },
  { tag: [tags.string, tags.character, tags.regexp], color: "var(--code-string)" },
  { tag: [tags.number, tags.bool, tags.atom], color: "var(--code-number)" },
  { tag: [tags.function(tags.variableName), tags.definition(tags.variableName)], color: "var(--code-function)" },
  { tag: tags.comment, color: "var(--muted)", fontStyle: "italic" },
]);

const fromOutside = Annotation.define();

export const mountImpl = (parent, options) => {
  const leave = (atEdge, effect) => (view) => {
    const { empty, head } = view.state.selection.main;
    if (!empty || !atEdge(view.state, head)) return false;
    effect();
    return true;
  };
  const onFirstLine = (state, head) => state.doc.lineAt(head).number === 1;
  const onLastLine = (state, head) => state.doc.lineAt(head).number === state.doc.lines;
  const grammar = Object.hasOwn(grammars, options.language) ? [grammars[options.language]()] : [];

  const view = new EditorView({
    parent,
    state: EditorState.create({
      doc: options.code,
      extensions: [
        keymap.of([
          { key: "ArrowUp", run: leave(onFirstLine, options.onLeaveUp) },
          { key: "ArrowDown", run: leave(onLastLine, options.onLeaveDown) },
          { key: "Escape", run: () => (options.onEscape(), true) },
          { key: "Mod-Enter", run: () => (options.onLeaveDown(), true) },
          { key: "Backspace", run: (v) => v.state.doc.length === 0 && (options.onRemove(), true) },
          ...closeBracketsKeymap,
          ...defaultKeymap,
          ...historyKeymap,
          indentWithTab,
        ]),
        lineNumbers(),
        history(),
        drawSelection(),
        indentOnInput(),
        bracketMatching(),
        closeBrackets(),
        highlightActiveLine(),
        syntaxHighlighting(colors),
        EditorView.contentAttributes.of({ "aria-label": `Código em ${options.language}` }),
        EditorView.updateListener.of((update) => {
          if (update.docChanged && !update.transactions.some((t) => t.annotation(fromOutside))) options.onChange(update.state.doc.toString())();
        }),
        ...grammar,
      ],
    }),
  });

  return {
    destroy: () => view.destroy(),
    focus: (atEnd) => () => {
      if (view.hasFocus) return;
      view.dispatch({ selection: { anchor: atEnd ? view.state.doc.length : 0 } });
      view.focus();
    },
    sync: (code) => () => {
      if (view.state.doc.toString() === code) return;
      view.dispatch({
        changes: { from: 0, to: view.state.doc.length, insert: code },
        annotations: fromOutside.of(true),
      });
    },
  };
};
