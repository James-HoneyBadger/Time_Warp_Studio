# Enhancement Report

The refinement pass that followed the machine consolidation. This records what was
verified against the code and the gates, what is deliberately left alone, and the
roadmap that remains. It is a report, not a change: the product already meets the
priorities below, and each claim here is one the gates check.

## What was verified

| Priority | State |
| --- | --- |
| Language correctness | Ten native engines; `time_warp_gates golden` reports **0 differences** against the 636-program corpus, `commands` reports **all 535 command rows behaved**, and the roadmap records **nothing open** in interpreter defects |
| Development experience | Editor with gutter, current-line, per-language colouring, completion, context help, formatting, minimap, outline and two panes; projects; a persistent REPL per language; a streaming console with clickable line links |
| Debugging | Breakpoints, pause, continue, step in/over/out, call stack, watch expressions and data breakpoints in all ten; reverse execution in eight |
| Graphics and multimedia | Live turtle canvas with zoom, pan, grid, auto-fit, scrubber, GIF recording, PNG/JPEG/BMP/SVG export, sprite and pixel read-back; sound with notation and WAV export |
| Education | 20 lessons with 60 checkpoints checked by running the learner's program; notebooks; examples; rosters and marking |
| User interface | 35 themes through one token layer, high contrast, the 100/125/150% text ladder, focus and presentation modes, keyboard navigation |
| Safety and reliability | File access confined to the run's directory (`confined_path`); a port policy for serial and parallel devices; a two-million-statement or ten-second budget in every engine; autosave and version history |
| Automation and extensibility | Local JSON-RPC over stdin and stdout; the `twc` terminal compiler; native C++ libraries |
| Browser edition | The same application to WebAssembly: every language, the debugger, the REPL, the example corpus and a project volume that survives a reload |

The one statement the project makes about its own completeness is the honest one:
the gates are the evidence, and they are all green at the head of
`studio/remove-machines`.

## Known limitations, stated plainly

- **Smalltalk has no rewind.** Smalltalk runs as one whole-program call
  (`execute_smalltalk`), not as a step-based executor like Logo and Forth, so there
  is no statement boundary for a checkpoint to land on. Closing this means
  restructuring the engine into a step loop or snapshotting the whole object heap,
  and neither is attempted here: the mission says not to compromise runtime
  correctness to force unsupported checkpoint behaviour.
- **Scheme has no rewind.** Scheme's state is an arena and a continuation chain on its
  own machine, not the shared snapshot the line loop and the step-based executors
  use. It is kept out of the rewind count for the same reason.
- **Five packaging items are not built on purpose** — automatic update check, Snap,
  arm64 AppImage, fully static build, and publishing to a distro repository. Each is
  a scope decision, recorded in `native/share/unbuilt.txt` and `docs/maintainer/roadmap.md`.

## Remaining roadmap

There is no invented plan for the next release; the roadmap records what is real:

1. **Smalltalk reverse execution**, if and when the engine gains a step-based loop —
   the one capability the product visibly lacks.
2. **Scheme reverse execution**, as a continuation-chain checkpoint, investigated
   separately from Smalltalk.
3. **The open five** in `native/share/unbuilt.txt`, each a maintainer decision about
   scope rather than a task.
4. **The standing invitation to add a language**, whose shape `CONTRIBUTING.md`
   documents and whose gates say so at every step it is missed.

## What was deliberately not changed

The product's own rule — prefer completing and polishing existing features over
introducing new ones — applies to this pass. With no failing gate, no reproducing
defect and no `TODO` marker in the tree, further edits would be change for its own
sake. The ten languages, the shared studio and the safety boundaries are the
features; they are complete, and they are tested.
