// Tern's modes (src/vim/engine.zig): which key moves between normal,
// insert, replace, the three visual modes and the command line, and when
// edits become an undo step. After each key, normal mode with nothing
// pending commits (Vim.key), so a whole insert is one step.
//
// s and S are Doom's avy jumps (src/vim/jump.zig, decision 31): two
// characters, then a label. They start in normal, visual and
// operator-pending modes, hold the mode and any operator while they read,
// and land as a motion. Esc ends the jump and drops the operator but
// keeps a selection.
module modal {
  type Mode = Normal | Insert | Replace | Visual | VisualLine | VisualBlock | Cmdline

  type Key = Esc | KInsert | KReplace | Kv | KV | KCtrlV | KColon | KEnter
    | KOp | KChangeOp | KMotion | KType | KEdit | KCount
    | KJump    // s or S
    | KLand    // the key that picks one target: a label, or a sole match's second character
    | KNone    // a second character nothing visible matches

  var mode: Mode
  type Pend = NoPend | CountPend | OpPend | ChangePend

  var pend: Pend      // a count or an operator waits for more keys
  type Jump = NoJump | Char1 | Char2 | Labels

  var jump: Jump      // s or S waits for its characters or a label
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

  // A key with a jump under way, or one that starts or is no jump.
  pure def jumpStep(m: Mode, p: Pend, j: Jump, k: Key): (Mode, Pend, Jump, bool) =
    if (j == NoJump) {
      if (k == KJump and (m == Normal or isVisual(m))) (m, p, Char1, false)
      else {
        // Elsewhere s is text, a command-line character, or (KLand, KNone)
        // a key that is no jump: a motion, or nothing.
        val k2 = if (k == KJump) KType else if (k == KLand) KMotion else if (k == KNone) KType else k
        val r = keyStep(m, p, k2)
        (r._1, r._2, NoJump, r._3)
      }
    }
    else if (k == Esc) (m, NoPend, NoJump, false)
    else if (j == Char1) (m, p, Char2, false)
    else if (j == Char2 and k == KNone) (m, NoPend, NoJump, false)   // zero candidates
    else if (j == Char2 and k != KLand) (m, p, Labels, false)
    else if (k == KLand) {
      val r = keyStep(m, p, KMotion)                               // lands as a motion
      (r._1, r._2, NoJump, r._3)
    }
    else (m, p, Labels, false)                                     // no such candidate: wait

  action init = all { mode' = Normal, pend' = NoPend, jump' = NoJump, dirty' = false, steps' = 0 }

  action press(k: Key): bool = {
    val r = jumpStep(mode, pend, jump, k)
    val d = dirty or r._4
    val idle = r._1 == Normal and r._2 == NoPend and r._3 == NoJump
    all {
      steps < 4,
      mode' = r._1,
      pend' = r._2,
      jump' = r._3,
      dirty' = if (idle) false else d,
      steps' = if (idle and d) steps + 1 else steps,
    }
  }

  action step = nondet k = Set(Esc, KInsert, KReplace, Kv, KV, KCtrlV, KColon, KEnter, KOp, KChangeOp, KMotion, KType, KEdit, KCount, KJump, KLand, KNone).oneOf()
    press(k)

  // Only normal mode waits for an operator's motion or a count.
  val pendingOnlyInNormal = pend != NoPend implies mode == Normal
  // Normal mode with nothing pending has committed every edit.
  val idleIsCommitted = (mode == Normal and pend == NoPend and jump == NoJump) implies not(dirty)
  // A jump reads only in normal (with or without an operator) and visual modes.
  val jumpOnlyInNormalOrVisual = jump != NoJump implies (mode == Normal or isVisual(mode))
  // A jump in visual mode carries no operator: the selection is the range.
  val jumpInVisualHasNoOperator = (jump != NoJump and isVisual(mode)) implies pend == NoPend
  val inv = pendingOnlyInNormal and idleIsCommitted and jumpOnlyInNormalOrVisual and jumpInVisualHasNoOperator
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
  // d s a b <label>: the operator waits through the jump, then deletes as one step.
  run jumpDeleteIsOneStepTest = init.then(press(KOp)).then(press(KJump)).then(press(KType)).then(press(KType))
    .expect(jump == Labels and pend == OpPend and not(dirty))
    .then(press(KType)).expect(jump == Labels and pend == OpPend)
    .then(press(KLand)).expect(jump == NoJump and pend == NoPend and steps == 1)
  // c s with a sole match goes straight to insert mode.
  run jumpChangeEntersInsertTest = init.then(press(KChangeOp)).then(press(KJump)).then(press(KType)).then(press(KLand))
    .expect(mode == Insert and jump == NoJump and dirty)
  // Esc in a visual jump ends the jump and keeps the selection; the next Esc leaves.
  run jumpEscapeKeepsVisualTest = init.then(press(Kv)).then(press(KJump)).then(press(KType)).then(press(Esc))
    .expect(mode == Visual and jump == NoJump).then(press(Esc)).expect(mode == Normal)
  // Zero candidates drop the operator and edit nothing.
  run jumpNoMatchDropsOperatorTest = init.then(press(KOp)).then(press(KJump)).then(press(KType)).then(press(KNone))
    .expect(mode == Normal and pend == NoPend and jump == NoJump and steps == 0)
  // While labels show, keys are characters, not commands: v and : change nothing.
  run jumpKeysAreNotCommandsTest = init.then(press(KJump)).then(press(Kv)).then(press(KColon)).then(press(KInsert))
    .expect(mode == Normal and jump == Labels and not(dirty))
}
