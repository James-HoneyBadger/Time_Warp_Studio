<!-- history: all -->

# Before-and-After Architecture Report

What the transformation removed, retained and changed as Time Warp Universe
became the classic-language workstation. This is the record for maintainer
review; nothing here is a promise about a future release.

## 1. What was removed

The three computer subsystems and every file, test, example, document, build
target and packaging entry that existed only for them.

### CHIP-8 and SuperChip

- Engine: `timewarp_chip8_engine` (`native/src/lang/chip8.cpp`,
  `native/include/timewarp/lang/chip8.hpp`)
- Window: `timewarp_chip8_ui` (`native/src/ui/chip8_{archive,emulator,library,
  screen,text,window}.cpp` and their headers)
- Application: `time_warp_chip8`
- Data: `native/share/chip8_archive.json`
- Tests: `chip8_engine_tests`, `chip8_emulator_tests`, plus the CHIP-8 editor
  run path and the `.ch8` document codec
- Examples: `Examples/chip8/` (18 listings)
- Documents: `docs/chip8/`, `docs/tutorials/chip8.md`
- Desktop entry: `packaging/linux/time-warp-chip8.desktop`

### HB-1 (1982)

- Window: `timewarp_hb1_ui` (`retro_computer_*.cpp`, `hb_{bbs,clock,dos,memory,
  tube}.cpp`, `machine_{image,voice}.cpp`, `retro_settings.cpp` and their
  headers)
- Application: `time_warp_hb1`
- Tests: `retro_computer_tests` and the `native/tests/retro/` cases
- Examples: `Examples/hb1/` (9 programs and `HBWARP.dsk`)
- Documents: `docs/hb1/`
- Desktop entry: `packaging/linux/time-warp-hb1.desktop`

### HB-2 (1992)

- Engine: `timewarp_hb2` (`native/src/hb2/`, `native/include/timewarp/hb2/`)
- Window: `timewarp_hb2_ui` (`hb2_window.cpp`)
- Application: `time_warp_hb2`
- Tests: `hb2_tests`, `ui_layout_hb2_tests.cpp`
- Examples: `Examples/hb2/` (9 assembly listings)
- Documents: `docs/hb2/`
- Desktop entry: `packaging/linux/time-warp-hb2.desktop`

### Shared plumbing that served only the machines

- `MainWindow::launchMachine` and the **Tools** menu
- `NativeRunner::set_chip8` and its `chip8_` state
- the `?machine=` deep-link parameter
- `SoundPlayer::playPcm` (the four-channel PCM path the HB-2 window used)
- the CHIP-8 codec helpers (`romTextToBytes`, `romBytesToText`,
  `chip8RomExtensions`, `isChip8RomFile`)
- `time_warp_check --language chip8` and the smoke gate's CHIP-8 row

## 2. What was retained

- The ten language engines: BASIC, APL, Logo, PILOT, FOCAL, Scheme, COMAL,
  REXX, Smalltalk, Forth, and the shared interpreter loop
- The expression evaluator, lexer and token layer
- The explicit-stack Scheme machine
- The turtle canvas, its command queue, and the drawing bridge
- The debugger and reverse execution shared by all ten languages
- The language-level memory and device bus (`Interpreter::MachineBus`, `PEEK`,
  `POKE`, `STICK`, `STRIG`, `SYS`) — the language facilities that do not
  require the removed computers
- Audio (`SOUND`, `PLAY`, WAV export), SQLite, projects, lessons and classroom
- The JSON-RPC API, `twc`, the command-line tools and the gates
- The IDE, the WebAssembly edition and the player artifact

## 3. Reduced dependencies

- Qt Network is no longer found or linked: the CHIP-8 homebrew archive was the
  only consumer.
- The CHIP-8 engine and HB-2 libraries no longer link into `timewarp_ui_core`
  or `time_warp_check`.
- No dependency was added; the standard library and Qt set are unchanged.

## 4. Build changes

Removed CMake targets:

| Target | Kind | Was |
| --- | --- | --- |
| `timewarp_chip8_engine` | library | CHIP-8 assembler and machine |
| `timewarp_hb2` | library | HB-2 processor, bus and devices |
| `timewarp_chip8_ui` | library | CHIP-8 window |
| `timewarp_hb1_ui` | library | HB-1 window |
| `timewarp_hb2_ui` | library | HB-2 window |
| `time_warp_chip8`, `time_warp_hb1`, `time_warp_hb2` | executables | the three machine applications |
| `chip8_engine_tests`, `chip8_emulator_tests`, `retro_computer_tests`, `hb2_tests` | test suites | the machine suites |

`time_warp_check` no longer links `timewarp_chip8_engine`, and `time_warp_gates`
no longer carries the (already orphaned) HB-2 gate.

## 5. Test changes

| Measure | Before | After |
| --- | --- | --- |
| CTest suites | 28 | 24 |
| Example programs | 77 | 68 |
| Smoke gate | 94 | 67 |
| Command matrix | 535 | 535 |
| Parity corpus | 636 | 636 |

The four removed suites covered only the machines; the retained 24 cover the ten
languages and the Studio. The command matrix and parity corpus are unchanged
because the machines were never rows in the language registry.

## 6. Compatibility implications

- `.ch8`, `.c8`, `.rom` and `.bin` documents no longer open as CHIP-8 programs
  in the editor; the COSMAC VIP project owns them.
- The **Tools** menu is gone: the machine applications were the only entries.
- `time_warp_check --language chip8` no longer exists; the ten language keys are
  unchanged.
- The `?machine=` deep-link parameter no longer parses.
- Language-level `PEEK`/`POKE`/`STICK`/`STRIG`/`SYS` are retained and behave as
  before within a language's own address space.
- The Kestrel family and COSMAC VIP are separate projects; Studio runs without
  them and never downloads or installs them.

## 7. Where the removed systems live

The complete 31.0.2 implementations are preserved in the
`archive/time-warp-universe` branch and the annotated tag
`archive/time-warp-universe-31.0.2`. The destinations are
[HB Computers](https://github.com/James-HoneyBadger/HB_Computers) (Kestrel and
Kestrel 16) and [COSMAC VIP](https://github.com/James-HoneyBadger/CHIP-8)
(CHIP-8). The per-feature classification is in
[FINAL_FEATURE_MATRIX.md](FINAL_FEATURE_MATRIX.md), and the verification
evidence is in [VERIFICATION_REPORT.md](VERIFICATION_REPORT.md).
