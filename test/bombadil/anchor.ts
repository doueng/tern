// Bombadil over a bottom-anchored view (T442): a buffer of long and short
// lines, at its end as a varv transcript or detail pane is, through random
// resizes, side and stacked splits opened and closed, the file tree at the
// left edge (SPC e, oil-style, as oilfm opens beside a pane), soft wrap on
// and off, and lines deleted and restored. run.sh 60 anchor runs it.
//
// The rule, from the screen alone: a window that shows the buffer's last
// line (END-OF-VIEW) never shows blank rows under it unless its first row is
// the buffer's first (BEGIN), so the whole text fits. No key here scrolls
// past the end on purpose (zt, C-e), the one way Vim leaves such rows.
import { always, eventually, now } from "@antithesishq/bombadil";
import { actions, extract, weighted } from "@antithesishq/bombadil/terminal";

const ESC = "\x1b";
const END = "END-OF-VIEW";
const key = (k: string) => ({ TypeText: { Regexp: k.replace(/[.\[\]$^\\*+?(){}|]/g, (c) => "\\" + c) } });

// A window's mode line names the file; the tree's rows sit in other columns.
const isStatus = (seg: string) => /anchor\.txt/.test(seg) && !/^\s{2}/.test(seg);

type Screen = { lines: string[]; mode: string | null; endShown: boolean; gaps: string[] };

const screen = extract((s): Screen => {
  const n = s.grid.size.rows;
  const lines: string[] = [];
  for (let i = 0; i < n; i++) lines.push(s.grid.rowText(i));
  const m = lines.map((l) => l.split("│").map((p) => p.match(/^ ?([A-Z-]+) /)?.[1]).find((x) => x)).find((x) => x) ?? null;
  const gaps: string[] = [];
  let endShown = false;
  for (let y = 0; y < n - 1; y++) {
    const x = lines[y].indexOf(END);
    if (x < 0) continue;
    endShown = true;
    // The window's columns: between the separators around the marker.
    const a = lines[y].lastIndexOf("│", x) + 1;
    const z0 = lines[y].indexOf("│", x);
    const z = z0 < 0 ? lines[y].length : z0;
    const seg = (r: number) => (lines[r] ?? "").slice(a, z);
    // Up to the window's first row: the row under a mode line, or row 0.
    let top = y;
    while (top > 0 && !isStatus(seg(top - 1)) && !/^─+$/.test(seg(top - 1).trim())) top--;
    // Down to its mode line, counting rows with nothing or ~ on them.
    let blank = 0;
    let r = y + 1;
    while (r < n - 1 && !isStatus(seg(r))) {
      const t = seg(r).trim();
      if (t === "" || t === "~") blank++;
      r++;
    }
    if (blank > 0 && !seg(top).includes("BEGIN")) gaps.push(`row ${y} col ${a}: ${blank} blank rows under the end, first row "${seg(top).trim().slice(0, 30)}"`);
  }
  return { lines, mode: m, endShown, gaps };
});
const sc = () => screen.current;

// No blank rows under the end where lines above could show. A resize shows
// the old screen reflowed until Tern redraws, so a gap must be gone within
// 1 s rather than on the very next screen.
export const endStaysAtBottom = always(now(() => sc().gaps.length > 0).implies(eventually(() => sc().gaps.length === 0).within(1, "seconds")));

// Tern never shows a Zig panic or a Clojure stack trace.
export const noCrash = always(() => !sc().lines.some((l) => /panic|reached unreachable|Exception|integer overflow/.test(l)));

const NORMAL = () => sc().mode === "NORMAL";

export const resize = weighted([
  [4, actions(() => [{ Resize: { columns: [30, 140], rows: [8, 40] } }])],
]).when(NORMAL);

export const inNormal = weighted([
  // To the end, and around it.
  [4, actions(() => [key("G")])],
  [2, actions(() => [key("k"), key("j"), key("5k"), key("gk"), key("gj"), key("gg")])],
  // Shorter and longer text at the end: the line above the last deleted,
  // then put back.
  [2, actions(() => [key("Gkdd"), key("u")])],
  // Splits beside and under, closed again; the file tree at the left edge.
  [3, actions(() => [key(":vsplit\r"), key(":split\r"), key(":close\r"), key(" e")])],
  [1, actions(() => [key(" tw")])],
]).when(NORMAL);

// Anywhere else (a prompt, the tree's own modes): back to normal mode.
export const elsewhere = actions(() => [key(ESC), key(ESC + ":close\r")]).when(() => !NORMAL());
