// Bombadil drives rel/tern in a terminal with random Vim keys and checks
// these rules on every screen. The modal ones are specs/quint/modal.qnt's,
// seen from outside.
import { always, eventually, next, now } from "@antithesishq/bombadil";
import { actions, extract, weighted } from "@antithesishq/bombadil/terminal";

const ESC = "\x1b";
const MODES = ["NORMAL", "REC", "INSERT", "REPLACE", "VISUAL", "V-LINE", "V-BLOCK", "COMMAND"];

type View = { drawn: boolean; mode: string | null; key: string | null; lines: string[]; line: number; col: number; dirty: boolean;
  bottom: string; jumping: boolean; escEndsVisualJump: boolean; afterMacro: boolean; prompt: boolean; readonly: boolean };

const VISUALS = ["VISUAL", "V-LINE", "V-BLOCK"];

function typed(a: any): string | null {
  if (!a || !a.TypeText) return null;
  return typeof a.TypeText === "string" ? a.TypeText : (a.TypeText.text ?? null);
}

let drawn = false;
// The state before this one: Escape in a visual-mode jump ends only the jump.
let prevJumping = false;
let prevMode: string | null = null;
// A surround key that waits for more (ds, dS, cs, ys) may leave keys
// pending that the screen does not show, so the next keys mean something
// else until Escape. A replayed macro (@a) may call itself and keep Tern
// busy for millions of keys (natives.zig drain's guard), so after one the
// rules about a key's immediate effect no longer hold for the run.
let afterMacro = false;
let macroPlayed = false;
const PENDING = ["@a", "ds", "dS", "cs", "ys"];
const view = extract((s): View => {
  const n = s.grid.size.rows;
  const lines: string[] = [];
  for (let i = 0; i < n; i++) lines.push(s.grid.rowText(i));
  const status = lines[n - 2] ?? "";
  const m = status.match(/^ ?([A-Z-]+) /);
  const lc = status.match(/(\d+):(\d+)\s*$/);
  if (m) drawn = true;
  const mode = m && MODES.includes(m[1]) ? m[1] : null;
  const bottom = lines[n - 1] ?? "";
  // s and S prompt as avy does (char 1:, char 2:), then jump: while labels show.
  const jumping = /^(char [12]|jump):/.test(bottom);
  const key = typed(s.lastAction);
  const escEndsVisualJump = key === ESC && prevJumping && VISUALS.includes(prevMode ?? "");
  prevJumping = jumping;
  prevMode = mode;
  if (key === "@a") macroPlayed = true;
  if (key !== null && PENDING.includes(key)) afterMacro = true;
  else if (key === ESC && !macroPlayed) afterMacro = false;
  return {
    drawn,
    mode,
    key,
    lines,
    line: lc ? parseInt(lc[1], 10) : 0,
    col: lc ? parseInt(lc[2], 10) : 0,
    dirty: / ●/.test(status),
    // A read-only buffer (*hover*) refuses typing with E21.
    readonly: / \[RO\]/.test(status),
    bottom,
    jumping,
    escEndsVisualJump,
    afterMacro,
    // A prompt above the status line reads keys while the mode stays: M-x,
    // any picker ("References: query_   3/40") and LSP rename. Its title
    // row starts at column 1, where text rows have the gutter's 2 columns.
    prompt: lines.some((l) => /^\s*M-x /.test(l)) || /^ [A-Z][\w -]*: /.test(lines[n - 3] ?? ""),
  };
});
const v = () => view.current;

// Once Tern has drawn, the status line always names one mode.
export const modeShown = always(() => !v().drawn || v().mode !== null);

// Escape returns to normal mode from every mode (modal.qnt, escapeFromEveryModeTest),
// except that in a visual-mode jump it ends only the jump (jumpEscapeKeepsVisualTest).
export const escapeReachesNormal = always(
  now(() => v().key === ESC && !v().escEndsVisualJump).implies(eventually(() => v().mode === "NORMAL" || v().mode === "REC").within(1, "seconds")));

// ...and there Escape keeps the selection.
export const escapeInVisualJumpKeepsVisual = always(
  now(() => v().escEndsVisualJump).implies(eventually(() => VISUALS.includes(v().mode ?? "") && !v().jumping).within(1, "seconds")));

// A jump reads only in normal or visual mode (modal.qnt, jumpOnlyInNormalOrVisual).
export const jumpOnlyInNormalOrVisual = always(() => !v().jumping || ["NORMAL", "REC", ...VISUALS].includes(v().mode ?? ""));

// While a jump reads its characters and labels, the cursor stays put.
export const jumpHoldsCursor = always(() => {
  const was = v();
  return next(() => !was.jumping || !v().jumping || (v().line === was.line && v().col === was.col));
});

// s in normal mode, with nothing pending, prompts for the first character.
export const jumpPrompts = always(() => {
  const was = v();
  return next(() => !(v().key === "s" && was.mode === "NORMAL" && !was.jumping && was.key !== "q" && !was.afterMacro && !was.prompt) || v().bottom.startsWith("char 1:"));
});

// j and k move one line at most, by visual rows with wrap on or by lines
// with it off; over a closed fold (org-ellipsis on screen) they skip its
// lines, as in Vim.
const folded = (s: View) => s.lines.some((l) => /\S \.\.\.\s*$/.test(l));
export const jkMoveOneLine = always(() => {
  const was = v();
  return next(() => !(was.mode === "NORMAL" && !was.jumping && !was.afterMacro && !was.prompt && !folded(was) && (v().key === "j" || v().key === "k")) || Math.abs(v().line - was.line) <= 1);
});

// Line and column are 1-based and stay on the screen's scale.
export const positionSane = always(() => v().line >= 1 && v().col >= 1);

// Tern never shows a Zig panic or a Clojure stack trace.
export const noCrash = always(() => !v().lines.some((l) => /panic|reached unreachable|Exception|integer overflow/.test(l)));

// A word typed in insert mode shows on the screen, unless the buffer is
// read-only.
export const typedWordShows = always(() => {
  const was = v().mode;
  return next(() => {
    const k = v().key;
    // A view scrolled right (Vim's sidescroll 1) may hide the word's first
    // letters, so its last two must show.
    return was !== "INSERT" || v().readonly || k === null || !/^[a-z]{3,6}$/.test(k) || v().lines.some((l) => l.includes(k.slice(-2)));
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
  [2, actions(() => [key("s"), key("S"), key("ds"), key("dS"), key("cs"), key("ys")])],
  // Soft wrap on and off (SPC t w), and visual-row moves while it is on.
  [1, actions(() => [key(" tw"), key("gj"), key("gk"), key("5j")])],
]).when(() => (v().mode === "NORMAL" || v().mode === "REC") && !v().jumping);

// Inside a jump: pairs the sample (default.clj) has many of, single
// characters, then home-row labels, a miss, Escape.
export const inJumpChars = weighted([
  [6, actions(() => [key("(d"), key("de"), key("t/"), key("an"), key("e "), key("  "), key("re")])],
  [3, actions(() => [key("a"), key("e"), key("n"), key(" "), key("("), key("\r"), key("Z")])],
  [1, actions(() => [key(ESC)])],
]).when(() => /^char [12]:/.test(v().bottom));

export const inJumpLabels = weighted([
  [8, actions(() => [key("a"), key("s"), key("d"), key("f"), key("g"), key("h"), key("j"), key("k"), key("l")])],
  [1, actions(() => [key("x"), key("Z")])],
  [1, actions(() => [key(ESC)])],
]).when(() => v().bottom.startsWith("jump:"));

export const inInsert = weighted([
  [6, actions(() => [{ TypeText: { Regexp: "[a-z]{3,6}" } }])],
  [1, actions(() => [key(" "), key("\r"), key("\x7f"), key("(")])],
  [3, actions(() => [key(ESC)])],
]).when(() => v().mode === "INSERT" || v().mode === "REPLACE");

export const inVisual = weighted([
  [4, actions(() => [key("j"), key("k"), key("w"), key("l"), key("o")])],
  [2, actions(() => [key("d"), key("y"), key(">"), key("c"), key("~")])],
  [1, actions(() => [key("v"), key("V"), key("\x16")])],
  [2, actions(() => [key("s"), key("S")])],
  [2, actions(() => [key(ESC)])],
]).when(() => VISUALS.includes(v().mode ?? "") && !v().jumping);

// The command line only substitutes, sorts or leaves: never :q or :w.
export const inCommand = weighted([
  [2, actions(() => [key("s/a/X/g\r"), key("sort\r"), key("noh\r")])],
  [1, actions(() => [key(ESC)])],
]).when(() => v().mode === "COMMAND");
