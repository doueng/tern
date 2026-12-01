// Bombadil over an Org buffer (T262): tern.ts's rules and keys, plus
// Org's keys (folding, heading motion, promote, move, TODO, tables) on a
// scratch copy of test/org/sample.org. run.sh 60 org runs it.
import { always } from "@antithesishq/bombadil";
import { actions, extract, weighted } from "@antithesishq/bombadil/terminal";
export * from "./tern.ts";

const ESC = "\x1b";
const key = (k: string) => ({ TypeText: { Regexp: k.replace(/[.\[\]$^\\*+?(){}|]/g, (c) => "\\" + c) } });

const screen = extract((s) => {
  const n = s.grid.size.rows;
  const lines: string[] = [];
  for (let i = 0; i < n; i++) lines.push(s.grid.rowText(i));
  const status = lines[n - 2] ?? "";
  const m = status.match(/^ ?([A-Z-]+) /);
  const body = lines.slice(0, n - 2);
  // A row that runs to the right edge means a line wider than the window,
  // so the view may be scrolled right and hide a heading's stars.
  const cols = s.grid.size.columns;
  const wide = body.some((l) => l.replace(/\s+$/, "").length >= cols - 1);
  return { lines: body, mode: m ? m[1] : null, folded: body.some((l) => /\S \.\.\.\s*$/.test(l)), wide };
});

// org-ellipsis follows only a line a fold can hang on: a heading, a
// block's first line or a drawer's.
export const ellipsisOnlyOnFoldable = always(() =>
  screen.current.wide || screen.current.lines.every((l) => !/\S \.\.\.\s*$/.test(l) || /(^|\s)\*+ |#\+begin_|:[A-Za-z_-]+:\s+\.\.\./i.test(l)));

export const inOrg = weighted([
  [6, actions(() => [key("\t"), key("\x1b[Z"), key("za"), key("zM"), key("zR"), key("zc"), key("zo")])],
  [5, actions(() => [key("gj"), key("gk"), key("gh"), key("gl"), key("]h"), key("[h")])],
  [3, actions(() => [key("\x1bh"), key("\x1bl"), key("\x1bj"), key("\x1bk"), key(">>"), key("<<")])],
  [2, actions(() => [key("\x1b[1;2C"), key("\x1b[1;2D"), key("\r"), key(" mx"), key(" mba")])],
  [1, actions(() => [key("\x1b\r")])],
  [1, actions(() => [key(ESC)])],
]).when(() => screen.current.mode === "NORMAL");
