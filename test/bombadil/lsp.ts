// Bombadil over a Rust buffer with test/lsp/fake_server.clj as its
// language server (T252): tern.ts's rules and keys, plus the LSP keys (gd,
// gr, K, SPC c a/r/f/x/X/k, C-SPC and ( in Insert mode), whose pickers and
// prompts Bombadil's next keys answer. run.sh 60 lsp runs it.
import { always } from "@antithesishq/bombadil";
import { actions, extract, weighted } from "@antithesishq/bombadil/terminal";
export * from "./tern.ts";

const key = (k: string) => ({ TypeText: { Regexp: k.replace(/[.\[\]$^\\*+?(){}|]/g, (c) => "\\" + c) } });

const screen = extract((s) => {
  const n = s.grid.size.rows;
  const lines: string[] = [];
  for (let i = 0; i < n; i++) lines.push(s.grid.rowText(i));
  const status = lines[n - 2] ?? "";
  const m = status.match(/^ ?([A-Z-]+) /);
  return { mode: m ? m[1] : null, bottom: lines[n - 1] ?? "" };
});

// The server stays up and every request finds its handler (*hover*, from
// SPC c k, rightly has no server).
export const serverAlive = always(() => !/rust-analyzer exited|nothing handles/.test(screen.current.bottom));

export const inLsp = weighted([
  [4, actions(() => [key("gd"), key("gD"), key("gr"), key("K")])],
  [2, actions(() => [key(" ca"), key(" cr"), key(" cf"), key(" cx"), key(" cX"), key(" ck")])],
]).when(() => screen.current.mode === "NORMAL");

export const inInsertLsp = weighted([
  [2, actions(() => [key("\x00"), key("add("), key(", ")])],
]).when(() => screen.current.mode === "INSERT");
