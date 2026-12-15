export { closeBrackets, closeBracketsKeymap } from "@codemirror/autocomplete";
export { defaultKeymap, history, historyKeymap, indentWithTab } from "@codemirror/commands";
export { cpp } from "@codemirror/lang-cpp";
export { javascript } from "@codemirror/lang-javascript";
export { python } from "@codemirror/lang-python";
export { rust } from "@codemirror/lang-rust";
export { sql } from "@codemirror/lang-sql";
export { HighlightStyle as highlightStyle, StreamLanguage as streamLanguage, bracketMatching, indentOnInput, syntaxHighlighting } from "@codemirror/language";
export { haskell } from "@codemirror/legacy-modes/mode/haskell";
export { shell } from "@codemirror/legacy-modes/mode/shell";
export { lua } from "@codemirror/legacy-modes/mode/lua";
export { Annotation as annotation, EditorState as editorState } from "@codemirror/state";
export { EditorView as editorView, drawSelection, highlightActiveLine, keymap, lineNumbers } from "@codemirror/view";
import { StateEffect, StateField } from "@codemirror/state";
import { Decoration, EditorView } from "@codemirror/view";

const setProblem = StateEffect.define();

export const problemField = StateField.define({
  create: () => Decoration.none,
  update: (marks, transaction) => {
    let next = transaction.docChanged ? Decoration.none : marks;
    for (const effect of transaction.effects) if (effect.is(setProblem)) next = effect.value;
    return next;
  },
  provide: (field) => EditorView.decorations.from(field)
});

export const markProblemImpl = (view, line) => {
  const doc = view.state.doc;
  const marks = line > 0 && line <= doc.lines
    ? Decoration.set([Decoration.line({ class: "cm-problem-line" }).range(doc.line(line).from)])
    : Decoration.none;
  view.dispatch({ effects: setProblem.of(marks) });
};
export { tags } from "@lezer/highlight";
