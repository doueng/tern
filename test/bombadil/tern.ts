// Bombadil drives rel/tern in a terminal with random Vim keys and checks
// these rules on every screen. The modal ones are specs/quint/modal.qnt's,
// seen from outside.
import { always, eventually, next, now } from "@antithesishq/bombadil";
import { actions, extract, weighted } from "@antithesishq/bombadil/terminal";

const ESC = "\x1b";
const MODES = ["NORMAL", "REC", "INSERT", "REPLACE", "VISUAL", "V-LINE", "V-BLOCK", "COMMAND"];

type View = { drawn: boolean; mode: string | null; hasPos: boolean; varvView: boolean; key: string | null; lines: string[]; line: number; col: number; dirty: boolean;
  bottom: string; jumping: boolean; escEndsVisualJump: boolean; afterMacro: boolean; prompt: boolean; readonly: boolean;
  jumpAsked: boolean; jumpOk: boolean; jumpMoved: boolean; wordTyped: string | null; jkOk: boolean; single: boolean };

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
// Bombadil reads the screen once Tern has written nothing for 50 ms, so a
// Tern that stalls longer (swapping, say) shows a screen from before the
// key: a rule about a key's effect waits for it up to 1 s instead of
// reading the next screen. prev is the screen before this one; settled the
// last one that differed from the one before it, and carried the keys sent
// since, which Tern may not have read yet.
let prev: View | null = null;
let settled: View | null = null;
let carried: string[] = [];
// An s that asked for a jump and the keys sent after it, until Tern draws.
let asked: { from: View; keys: string[] } | null = null;
// j and k move one line at most, by visual rows with wrap on or by lines
// with it off; over a closed fold (org-ellipsis on screen) they skip its
// lines, as in Vim.
const folded = (s: View) => s.lines.some((l) => /\S \.\.\.\s*$/.test(l));
const view = extract((s): View => {
  const n = s.grid.size.rows;
  const lines: string[] = [];
  for (let i = 0; i < n; i++) lines.push(s.grid.rowText(i));
  // Only the focused window's mode line names a mode. Side-by-side windows
  // (the file tree, SPC e) split a status row at │, and a window below (the
  // varv popup) puts its own mode line on the bottom status row, so the
  // focused one's may be higher up. Text rows start with the gutter's two
  // spaces, which ^ ?MODE does not match.
  const named = (p: string) => MODES.includes(p.match(/^ ?([A-Z-]+) /)?.[1] ?? "");
  let status = (lines[n - 2] ?? "").split("│")[0];
  for (let r = n - 2; r >= 0; r--) {
    const p = lines[r].split("│").find(named);
    if (p !== undefined) { status = p; break; }
  }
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
  const cur: View = {
    drawn,
    mode,
    key,
    lines,
    // A view such as *jj* shows no line:col; positionSane holds where one shows.
    hasPos: lc !== null,
    // varv's Inbox (SPC i, easily typed after a jump's space) has no mode line by
    // design (T426's nostatus glass panes); its thread list shows this legend.
    varvView: mode === null && lines.some((l) => /● you\s+◐ working/.test(l)),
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
    // row starts at column 1, where text rows have the gutter's 2 columns. A
    // picker's rows sit below its title, so its count tells it at any height.
    prompt: lines.some((l) => /^\s*M-x /.test(l) || /^ \S.*_   \d+\/\d+\s*$/.test(l)) ||
      /^ [A-Z][\w -]*: /.test(lines[n - 3] ?? ""),
    jumpAsked: false,
    jumpMoved: false,
    jumpOk: true,
    wordTyped: null,
    jkOk: true,
    single: false,
  };
  // Bombadil picks a key by the screen before it, so the key means what
  // that screen says only when Tern had drawn every key before it: when
  // that screen changed and no key since left the screen as it was.
  // A changed screen need not show every key sent: Tern may draw the first of
  // two before the second. So a screen counts as settled only when it changed
  // after one key, with none carried (single).
  const known = prev !== null && prev === settled && prev.single && carried.length === 0;
  // Two jumping screens are one jump only when this key is the only one
  // since the last drawn screen: a label then s, drawn as one, land one
  // jump and start another elsewhere.
  cur.jumpMoved = carried.length === 0 && prev !== null && prev.single && prev.jumping && jumping &&
    (prev.line !== cur.line || prev.col !== cur.col);
  // s in normal mode with nothing pending, q's register included.
  cur.jumpAsked = known && key === "s" && prev!.mode === "NORMAL" && !prev!.jumping && prev!.key !== "q" && !prev!.afterMacro && !prev!.prompt;
  cur.wordTyped = known && prev!.mode === "INSERT" && !cur.readonly && key !== null && /^[a-z]{3,6}$/.test(key) ? key : null;
  // j and k from a settled normal-mode screen move one line for each key
  // Tern may have read since; any other key among those may move further.
  const changed = prev === null || prev.bottom !== bottom || prev.line !== cur.line || prev.col !== cur.col || prev.mode !== mode || prev.lines.join("\n") !== lines.join("\n");
  const unseen = carried.length;
  if (key !== null && !changed) carried.push(key);
  else if (key !== null) {
    const ks = [...carried, key];
    const a = settled;
    if (a && a.single && a.mode === "NORMAL" && !a.jumping && !a.afterMacro && !a.prompt && !folded(a) && ks.every((k) => k === "j" || k === "k"))
      cur.jkOk = !a.hasPos || !cur.hasPos || Math.abs(cur.line - a.line) <= ks.length;
    carried = [];
  }
  // The first screen Tern draws after an s shows its prompt: char 1:, or
  // char 2:, jump: or zero candidates when later keys came in the same
  // read. Escape or a control key may end the jump unseen, and two
  // characters may land it at once.
  if (cur.jumpAsked) asked = { from: prev!, keys: [] };
  else if (asked && key !== null) asked.keys.push(key);
  if (asked && changed) {
    const ks = asked.keys;
    if (ks.length === 0) cur.jumpOk = bottom.startsWith("char 1:");
    else if (!ks.some((k) => /[\x00-\x1f\x7f]/.test(k)))
      cur.jumpOk = jumping || bottom.startsWith("zero candidates") ||
        (ks.join("").length >= 2 && (cur.line !== asked.from.line || cur.col !== asked.from.col));
    asked = null;
  }
  cur.single = changed && key !== null && unseen === 0;
  if (changed) settled = cur;
  prev = cur;
  return cur;
});
const v = () => view.current;

// Once Tern has drawn, the status line always names one mode.
export const modeShown = always(() => !v().drawn || v().mode !== null || v().varvView);

// Escape returns to normal mode from every mode (modal.qnt, escapeFromEveryModeTest),
// except that in a visual-mode jump it ends only the jump (jumpEscapeKeepsVisualTest).
// Only an Escape Tern read alone: term.zig takes ESC then a key in the same
// read as Alt+key, so when Tern is slow to read, Escape and the next key
// arrive as one Alt chord, and the screen after Escape shows it unread.
export const escapeReachesNormal = always(
  now(() => v().key === ESC && v().single && !v().escEndsVisualJump).implies(eventually(() => v().mode === "NORMAL" || v().mode === "REC" || v().varvView).within(1, "seconds")));

// ...and there Escape keeps the selection.
export const escapeInVisualJumpKeepsVisual = always(
  now(() => v().escEndsVisualJump).implies(eventually(() => VISUALS.includes(v().mode ?? "") && !v().jumping).within(1, "seconds")));

// A jump reads only in normal or visual mode (modal.qnt, jumpOnlyInNormalOrVisual).
export const jumpOnlyInNormalOrVisual = always(() => !v().jumping || ["NORMAL", "REC", ...VISUALS].includes(v().mode ?? ""));

// While a jump reads its characters and labels, the cursor stays put.
export const jumpHoldsCursor = always(() => !v().jumpMoved);

// s in normal mode, with nothing pending, prompts for the first character
// on the next screen Tern draws.
export const jumpPrompts = always(() => v().jumpOk);

export const jkMoveOneLine = always(() => v().jkOk);

// Line and column are 1-based and stay on the screen's scale.
export const positionSane = always(() => !v().hasPos || (v().line >= 1 && v().col >= 1));

// Tern never shows a Zig panic or a Clojure stack trace.
export const noCrash = always(() => !v().lines.some((l) => /panic|reached unreachable|Exception|integer overflow/.test(l)));

// A word typed in insert mode shows on the screen within 1 s, unless the
// buffer is read-only. A view scrolled right (Vim's sidescroll 1) may hide
// the word's first letters, so its last two must show.
export const typedWordShows = always(() => {
  const w = v().wordTyped ?? "";
  return now(() => w !== "").implies(eventually(() => v().lines.some((l) => l.includes(w.slice(-2)))).within(1, "seconds"));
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

// In varv's Inbox, q goes back to the file.
export const inVarv = weighted([
  [3, actions(() => [key("q")])],
  [1, actions(() => [key(ESC)])],
]).when(() => v().varvView);

// The command line only substitutes, sorts or leaves: never :q or :w.
export const inCommand = weighted([
  [2, actions(() => [key("s/a/X/g\r"), key("sort\r"), key("noh\r")])],
  [1, actions(() => [key(ESC)])],
]).when(() => v().mode === "COMMAND");
