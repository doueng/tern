// Tern's undo history (src/core/buffer.zig): versions form a tree, each
// with its parent and the child redo returns to. Edits since the last
// commit are pending; undo and redo commit them first, as Buffer does.
module undo {
  const MAX_EDITS: int

  type Buf = {
    text: List[int],   // each version's text, named by an int
    parent: List[int], // -1 for the first version
    redo: List[int],   // -1 when there is nothing to redo
    head: int,
    cur: int,          // the text now, committed or not
    pending: bool,
    fresh: int,        // the next new text an edit makes
  }

  var b: Buf

  pure def commit(s: Buf): Buf =
    if (not(s.pending)) s
    else if (s.cur == s.text[s.head]) { ...s, pending: false }
    else {
      val i = s.text.length()
      { ...s,
        text: s.text.append(s.cur),
        parent: s.parent.append(s.head),
        redo: s.redo.replaceAt(s.head, i).append(-1),
        head: i,
        pending: false }
    }

  pure def undoB(s0: Buf): Buf = {
    val s = commit(s0)
    val p = s.parent[s.head]
    if (p == -1) s
    else { ...s, redo: s.redo.replaceAt(p, s.head), head: p, cur: s.text[p] }
  }

  pure def redoB(s0: Buf): Buf = {
    val s = commit(s0)
    val r = s.redo[s.head]
    if (r == -1) s else { ...s, head: r, cur: s.text[r] }
  }

  action init = b' = { text: [0], parent: [-1], redo: [-1], head: 0, cur: 0, pending: false, fresh: 1 }

  // An edit makes a new text, or (an edit undone by hand) returns to the
  // committed one.
  action edit = all {
    b.fresh <= MAX_EDITS,
    b' = { ...b, cur: b.fresh, pending: true, fresh: b.fresh + 1 },
  }
  action revert = b' = { ...b, cur: b.text[b.head] }
  action doCommit = b' = commit(b)
  action doUndo = b' = undoB(b)
  action doRedo = b' = redoB(b)

  action step = any { edit, revert, doCommit, doUndo, doRedo }

  val headInRange = 0 <= b.head and b.head < b.text.length()
  val sameLengths = b.parent.length() == b.text.length() and b.redo.length() == b.text.length()
  // Parents come before children, so the history is a tree rooted at 0.
  val isTree = b.parent[0] == -1 and b.text.indices().forall(i => i == 0 or (0 <= b.parent[i] and b.parent[i] < i))
  // Committed, the text is the head version's.
  val committedIsHead = b.pending or b.cur == b.text[b.head]
  // Redo goes to a child.
  val redoIsChild = b.text.indices().forall(i => b.redo[i] == -1 or b.parent[b.redo[i]] == i)
  // No two versions in a row are equal: commit skips an empty step.
  val noEmptyStep = b.text.indices().forall(i => i == 0 or b.text[i] != b.text[b.parent[i]])

  val inv = headInRange and sameLengths and isTree and committedIsHead and redoIsChild and noEmptyStep
}

module undo3 {
  import undo(MAX_EDITS = 3).*

  run undoRedoRestoresTest = init.then(edit).then(doUndo).expect(b.cur == 0).then(doRedo).expect(b.cur == 1)
  run undoCommitsPendingTest = init.then(edit).then(edit).then(doUndo).expect(b.cur == 0 and b.text.length() == 2)
  run branchKeepsBothTest = init.then(edit).then(doCommit).then(doUndo).then(edit).then(doCommit)
    .expect(b.text.length() == 3 and b.parent[2] == 0 and b.redo[0] == 2)
  run emptyStepSkippedTest = init.then(edit).then(revert).then(doCommit).expect(b.text.length() == 1 and not(b.pending))
  run undoAtRootStaysTest = init.then(doUndo).expect(b.head == 0 and b.cur == 0)
}
