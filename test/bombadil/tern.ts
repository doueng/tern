// Bombadil drives rel/tern in a terminal with random Vim keys and checks
// these rules on every screen. The modal ones are specs/quint/modal.qnt's,
// seen from outside.
import { always, eventually, next, now } from "@antithesishq/bombadil";
import { actions, extract, weighted } from "@antithesishq/bombadil/terminal";

const ESC = "\x1b";
const MODES = ["NORMAL", "REC", "INSERT", "REPLACE", "VISUAL", "V-LINE", "V-BLOCK", "COMMAND"];

type View = { drawn: boolean; mode: string | null; key: string | null; lines: string[]; line: number; col: number; dirty: boolean };

function typed(a: any): string | null {
  if (!a || !a.TypeText) return null;
  return typeof a.TypeText === "string" ? a.TypeText : (a.TypeText.text ?? null);
}

let drawn = false;
const view = extract((s): View => {
  const n = s.grid.size.rows;
  const lines: string[] = [];
  for (let i = 0; i < n; i++) lines.push(s.grid.rowText(i));
  const status = lines[n - 2] ?? "";
  const m = status.match(/^ ?([A-Z-]+) /);
  const lc = status.match(/(\d+):(\d+)\s*$/);
  if (m) drawn = true;
  return {
    drawn,
    mode: m && MODES.includes(m[1]) ? m[1] : null,
    key: typed(s.lastAction),
    lines,
    line: lc ? parseInt(lc[1], 10) : 0,
    col: lc ? parseInt(lc[2], 10) : 0,
    dirty: / ●/.test(status),
  };
});
const v = () => view.current;

// Once Tern has drawn, the status line always names one mode.
export const modeShown = always(() => !v().drawn || v().mode !== null);

// Escape returns to normal mode from every mode (modal.qnt, escapeFromEveryModeTest).
export const escapeReachesNormal = always(
  now(() => v().key === ESC).implies(eventually(() => v().mode === "NORMAL" || v().mode === "REC").within(1, "seconds")));

// Line and column are 1-based and stay on the screen's scale.
export const positionSane = always(() => v().line >= 1 && v().col >= 1);

// Tern never shows a Zig panic or a Clojure stack trace.
export const noCrash = always(() => !v().lines.some((l) => /panic|reached unreachable|Exception|integer overflow/.test(l)));

// A word typed in insert mode shows on the screen.
export const typedWordShows = always(() => {
  const was = v().mode;
  return next(() => {
    const k = v().key;
    return was !== "INSERT" || k === null || !/^[a-z]{3,6}$/.test(k) || v().lines.some((l) => l.includes(k));
  });
});

const key = (k: string) => ({ TypeText: { Regexp: k.replace(/[.\[\]$^\\*+?(){}|]/g, (c) => "\\" + c) } });

export const inNormal = weighted([
  [8, actions(() => [key("h"), key("j"), key("k"), key("l"), key("w"), key("b"), key("e"), key("0"), key("$"), key("gg"), key("G")])],
  [3, actions(() => [key("x"), key("dd"), key("dw"), key("yyp"), key("J"), key("~"), key(">>"), key("3x"), key("2dd")])],
  [3, actions(() => [key("u"), key("\x12")])],
  [3, actions(() => [key("i"), key("a"), key("o"), key("O"), key("A"), key("cw"), key("R")])],
  [2, actions(() => [key("v"), key("V"), key("\x16")])],
  [1, actions(() => [key("qa"), key("q"), key("@a")])],
  [1, actions(() => [key(":")])],
  [1, actions(() => [key(ESC)])],
]).when(() => v().mode === "NORMAL" || v().mode === "REC");

export const inInsert = weighted([
  [6, actions(() => [{ TypeText: { Regexp: "[a-z]{3,6}" } }])],
  [1, actions(() => [key(" "), key("\r"), key("\x7f"), key("(")])],
  [3, actions(() => [key(ESC)])],
]).when(() => v().mode === "INSERT" || v().mode === "REPLACE");

export const inVisual = weighted([
  [4, actions(() => [key("j"), key("k"), key("w"), key("l"), key("o")])],
  [2, actions(() => [key("d"), key("y"), key(">"), key("c"), key("~")])],
  [1, actions(() => [key("v"), key("V"), key("\x16")])],
  [2, actions(() => [key(ESC)])],
]).when(() => ["VISUAL", "V-LINE", "V-BLOCK"].includes(v().mode ?? ""));

// The command line only substitutes, sorts or leaves: never :q or :w.
export const inCommand = weighted([
  [2, actions(() => [key("s/a/X/g\r"), key("sort\r"), key("noh\r")])],
  [1, actions(() => [key(ESC)])],
]).when(() => v().mode === "COMMAND");
