# Retained Components

The exact files and build targets that remain in Time Warp Studio. These are the
ten classic languages and the shared infrastructure that serves them. None of
them is machine-specific, and none may be removed by the consolidation.

## 1. The ten language engines

### Sources

- `native/src/lang/basic.cpp` — BASIC
- `native/src/lang/focal.cpp` — FOCAL
- `native/src/lang/pilot.cpp` — PILOT
- `native/src/lang/comal.cpp` — COMAL
- `native/src/lang/logo.cpp` — Logo
- `native/src/lang/apl.cpp` — APL
- `native/src/lang/scheme.cpp` — Scheme (entry; the machine is `native/src/scheme/`)
- `native/src/lang/rexx.cpp` — REXX
- `native/src/lang/smalltalk.cpp` — Smalltalk
- `native/src/lang/forth.cpp` — Forth
- `native/src/lang/interpreter.cpp` — the shared dispatch loop
- `native/src/lang/language.cpp`, `native/src/lang/repl.cpp` — identity and REPL

### Headers

- `native/include/timewarp/lang/` — all of it **except** `chip8.hpp`
  (`registry.hpp`, `language.hpp`, `executor.hpp`, `interpreter.hpp`,
  `turtle_host.hpp`, `value.hpp`, `screen_mode.hpp`, `raster.hpp`,
  `debug.hpp`, `watch.hpp`, `repl.hpp`, `file_paths.hpp`, `calendar.hpp`,
  `mersenne_random.hpp`, and the ten language headers)

The registry at `native/include/timewarp/lang/registry.hpp` holds exactly the ten
languages; it is not modified.

## 2. Shared language infrastructure

- `native/src/evaluator.cpp`, `native/include/timewarp/expr/` — the shared
  expression evaluator used by every arithmetic in every language
- `native/src/lexer.cpp`, `native/src/token.cpp`, `native/include/timewarp/core/` —
  the lexer and token layer
- `native/src/scheme/`, `native/include/timewarp/scheme/` — the explicit-stack
  Scheme machine
- `native/include/timewarp/lang/calendar.hpp`, `mersenne_random.hpp`,
  `file_paths.hpp` — shared language utilities

## 3. Studio application infrastructure

- `native/src/canvas/`, `native/include/timewarp/canvas/`,
  `native/include/timewarp/graphics/` — the turtle canvas and drawing surface
- `native/src/debugger/`, `native/include/timewarp/debugger/` — the debugger and
  reverse execution shared by all ten languages
- `native/src/audio/`, `native/include/timewarp/audio/` — sound for language
  programs (retained; it does not depend on the removed machines)
- `native/src/sql/`, `native/include/timewarp/sql/` — SQLite tab and the `SQL`
  statement in eight languages
- `native/src/project/`, `native/include/timewarp/project/` — `.twproject` files
- `native/src/lessons/`, `native/include/timewarp/lessons/` — the curriculum,
  verifier, progress and classroom tools
- `native/src/api/`, `native/include/timewarp/api/` — the JSON-RPC automation API
- `native/src/io/`, `native/include/timewarp/io/` — file and port I/O (the serial
  port policy stays; it serves language programs)

## 4. The IDE and its tools

- `native/src/ui/` — all of it **except** the machine windows listed in
  [REMOVAL_MANIFEST.md](REMOVAL_MANIFEST.md) (`chip8_*.cpp`, `retro_computer_*.cpp`,
  `hb_*.cpp`, `hb2_window.cpp`, `machine_*.cpp`, `retro_settings.cpp` and their
  headers)
- `native/include/timewarp/ui/` — likewise, minus the machine window headers
- `native/tools/time_warp_ide.cpp` — the application
- `native/tools/check.cpp`, `native/tools/gates/`, `native/tools/twc/`,
  `native/tools/lang_cli.cpp`, `native/tools/eval_cli.cpp`,
  `native/tools/scheme_cli.cpp`, `native/tools/scheme_bench.cpp`,
  `native/tools/bench.cpp`, `native/tools/time_warp_api.cpp`,
  `native/tools/learn.cpp`, `native/tools/teach.cpp`, `native/tools/player.cpp`,
  `native/tools/icon/` — the gates, the compiler and the command-line tools

## 5. Data and examples

- `native/share/lessons.json`, `native/share/snippets.json`,
  `native/share/command_rows.json`, `native/share/counts.txt`,
  `native/share/unbuilt.txt`
- `Examples/{apl,basic,comal,focal,forth,logo,pilot,rexx,scheme,smalltalk}/` —
  the 77 ten-language example programs
- `Examples/CATALOG.md` (updated to drop the machine sections)

## 6. Documentation

- `docs/user/`, `docs/languages/`, `docs/lessons/`, `docs/maintainer/`,
  `docs/project/`, `docs/INDEX.md` — with machine sections removed and counts
  corrected
- `docs/tutorials/` — **except** `chip8.md`

## 7. Build targets that remain

- `timewarp_expr`, `timewarp_scheme`, `timewarp_audio`, `timewarp_io`,
  `timewarp_lang`, `timewarp_canvas`, `timewarp_canvas_qt`, `timewarp_debugger`,
  `timewarp_sql`, `timewarp_project`, `timewarp_lessons`, `timewarp_api`
- `time_warp_ide`, `time_warp_check`, `time_warp_gates`, `time_warp_icon`,
  `time_warp_api`, `time_warp_learn`, `time_warp_teach`, `time_warp_player`,
  `lang_cli`, `expr_cli`, `scheme_cli`
- all language test suites (`lang_tests`, `lang_basic_tests`,
  `lang_apl_rexx_smalltalk_tests`, `lang_focal_pilot_comal_tests`,
  `lang_forth_tests`, `lang_logo_tests`, `lang_calendar_tests`,
  `lang_debugging_tests`, `lang_repl_tests`, `scheme_tests`, `evaluator_tests`,
  `lexer_tests`, `debug_tests`, `debugger_runner_tests`, `canvas_queue_tests`,
  `canvas_bridge_tests`, `turtle_canvas_tests`, `audio_tests`, `media_tests`,
  `sql_tests`, `project_tests`, `lessons_tests`, `classroom_tests`, `api_tests`,
  `cli_tests`, `player_tests`, `syntax_highlighter_tests`, `editor_services_tests`,
  `help_browser_tests`, `deeplink_tests`, `ui_document_*`, `ui_layout_*` minus
  `ui_layout_hb2_tests`)

## 8. Explicitly out of scope for removal

- The WebAssembly edition (`native/cmake/wasm.cmake`, the browser build) — it is
  the same application to another platform and must keep working after the
  machine windows are removed.
- The `twc` standalone compiler and the JSON-RPC API — both remain.
- The historical archive (`docs/project/`) — the PySide6 history and release
  records stay, and the machine history is preserved in the archival branch and
  tag.
