// Tern's modes (src/vim/engine.zig): which key moves between normal,
// insert, replace, the three visual modes and the command line, and when
// edits become an undo step. After each key, normal mode with nothing
// pending commits (Vim.key), so a whole insert is one step.
module modal {
  type Mode = Normal | Insert | Replace | Visual | VisualLine | VisualBlock | Cmdline

  type Key = Esc | KInsert | KReplace | Kv | KV | KCtrlV | KColon | KEnter
    | KOp | KChangeOp | KMotion | KType | KEdit | KCount

  var mode: Mode
  type Pend = NoPend | CountPend | OpPend | ChangePend

  var pend: Pend      // a count or an operator waits for more keys
  var dirty: bool     // edits not yet committed
  var steps: int      // undo steps committed

  pure def isVisual(m: Mode): bool = m == Visual or m == VisualLine or m == VisualBlock

  // The mode after a key, whether something stays pending, and whether
  // the key edited the text.
  pure def keyStep(m: Mode, p: Pend, k: Key): (Mode, Pend, bool) =
    match m {
      | Normal =>
        if (p == OpPend) match k {
          | KMotion => (Normal, NoPend, true)         // d{motion}
          | KOp => (Normal, NoPend, true)             // dd
          | KCount => (Normal, OpPend, false)         // d2w
          | _ => (Normal, NoPend, false)              // Esc or anything else cancels
        } else if (p == ChangePend) match k {
          | KMotion => (Insert, NoPend, true)         // c{motion}
          | KChangeOp => (Insert, NoPend, true)       // cc
          | KCount => (Normal, ChangePend, false)
          | _ => (Normal, NoPend, false)
        } else match k {                               // nothing or a count pending
          | KInsert => (Insert, NoPend, false)
          | KReplace => (Replace, NoPend, false)
          | Kv => (Visual, NoPend, false)
          | KV => (VisualLine, NoPend, false)
          | KCtrlV => (VisualBlock, NoPend, false)
          | KColon => (Cmdline, NoPend, false)
          | KOp => (Normal, OpPend, false)
          | KChangeOp => (Normal, ChangePend, false)
          | KCount => (Normal, CountPend, false)
          | KEdit => (Normal, NoPend, true)           // x, p, J ...
          | _ => (Normal, NoPend, false)              // a motion moves, Esc clears
        }
      | Insert => match k { | Esc => (Normal, NoPend, false) | _ => (Insert, NoPend, k == KType) }
      | Replace => match k { | Esc => (Normal, NoPend, false) | _ => (Replace, NoPend, k == KType) }
      | Cmdline => match k {
          | Esc => (Normal, NoPend, false)
          | KEnter => (Normal, NoPend, true)           // an ex command may edit
          | _ => (Cmdline, NoPend, false)
        }
      | _ => match k {                                // the visual modes
          | Esc => (Normal, NoPend, false)
          | Kv => if (m == Visual) (Normal, NoPend, false) else (Visual, NoPend, false)
          | KV => if (m == VisualLine) (Normal, NoPend, false) else (VisualLine, NoPend, false)
          | KCtrlV => if (m == VisualBlock) (Normal, NoPend, false) else (VisualBlock, NoPend, false)
          | KOp => (Normal, NoPend, true)              // d, y, > act on the selection
          | KChangeOp => (Insert, NoPend, true)
          | KEdit => (Normal, NoPend, true)
          | KColon => (Cmdline, NoPend, false)         // :'<,'>
          | _ => (m, NoPend, false)
        }
    }

  action init = all { mode' = Normal, pend' = NoPend, dirty' = false, steps' = 0 }

  action press(k: Key): bool = {
    val r = keyStep(mode, pend, k)
    val d = dirty or r._3
    val idle = r._1 == Normal and r._2 == NoPend
    all {
      steps < 4,
      mode' = r._1,
      pend' = r._2,
      dirty' = if (idle) false else d,
      steps' = if (idle and d) steps + 1 else steps,
    }
  }

  action step = nondet k = Set(Esc, KInsert, KReplace, Kv, KV, KCtrlV, KColon, KEnter, KOp, KChangeOp, KMotion, KType, KEdit, KCount).oneOf()
    press(k)

  // Only normal mode waits for an operator's motion or a count.
  val pendingOnlyInNormal = pend != NoPend implies mode == Normal
  // Normal mode with nothing pending has committed every edit.
  val idleIsCommitted = (mode == Normal and pend == NoPend) implies not(dirty)
  val inv = pendingOnlyInNormal and idleIsCommitted
}

module modal1 {
  import modal.*

  run insertIsOneStepTest = init.then(press(KInsert)).then(press(KType)).then(press(KType))
    .expect(dirty and steps == 0).then(press(Esc)).expect(mode == Normal and not(dirty) and steps == 1)
  run escapeFromEveryModeTest = init.then(press(Kv)).then(press(Esc)).expect(mode == Normal)
    .then(press(KColon)).then(press(Esc)).expect(mode == Normal)
    .then(press(KOp)).then(press(Esc)).expect(mode == Normal and pend == NoPend)
  run changeEntersInsertTest = init.then(press(KChangeOp)).then(press(KChangeOp)).expect(mode == Insert and dirty)
  run visualToggleTest = init.then(press(Kv)).then(press(KV)).expect(mode == VisualLine).then(press(KV)).expect(mode == Normal)
  run countedMotionMovesTest = init.then(press(KCount)).then(press(KMotion)).expect(pend == NoPend and steps == 0)
  run countedDeleteIsOneStepTest = init.then(press(KCount)).then(press(KOp)).then(press(KCount)).expect(pend == OpPend)
    .then(press(KMotion)).expect(pend == NoPend and steps == 1)
}
