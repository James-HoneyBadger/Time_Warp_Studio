<!-- history: all -->

# Final Feature Migration Matrix

Every machine-specific feature of Time Warp Universe, its source files, its
destination, its classification and the evidence. The classification vocabulary:

- **Verified migration** — the destination has an implementation with tests.
- **Verified destination equivalent** — the destination already had an equivalent.
- **Adapted** — transferred with documented differences.
- **Preserved in archive** — deliberately not transferred; recoverable from the
  Time Warp Universe archive.
- **Shared concept** — belongs to the language studio, not to a machine; the ten
  languages remain in Time Warp Studio.
- **Unresolved** — needs a maintainer decision.

## 1. CHIP-8 / SuperChip → COSMAC VIP

| Source feature | Source files | Destination equivalent | Adaptation | Tests | Status | Classification |
| --- | --- | --- | --- | --- | --- | --- |
| CHIP-8 interpreter (1977 opcodes and quirks) | `native/src/lang/chip8.cpp`, `native/include/timewarp/lang/chip8.hpp` | `chip8/machine.py` (`Chip8Machine`) | Behaviour ported 1:1 to Python; quirks documented | `test_emulator.py`, `test_machine.py`, `test_language.py` | Complete | Verified migration |
| SuperChip extensions (hi-res, `Dxy0`, scroll, RPL, `Fx30`, `00FD`) | same | `chip8/machine.py`, `docs/instruction-set.md` | Native vs SuperChip profiles | machine tests | Complete | Verified migration |
| Two-pass assembler and ROM loader | `assemble_chip8` in `chip8.cpp` | `chip8/assembler.py` (linking assembler) | Linking + `.include` stdlib added | `test_assembler.py` | Complete | Verified migration (strengthened) |
| Instruction stepping | `native/src/ui/chip8_emulator.cpp` | transport `o`/space, `F6`, inspector | GUI vs terminal bindings | `test_frontends.py` | Complete | Verified migration |
| Reverse execution (rewind) | `native/src/ui/chip8_emulator.cpp` | snapshot rewind in `chip8/emulator.py` | Same semantics: snapshots every quarter second, 30 s | `test_regressions.py` | Complete | Verified migration |
| Register inspection | `native/src/ui/chip8_window.cpp` | `chip8/inspector.py`, `--inspector` | — | `test_frontends.py` | Complete | Verified migration |
| Memory inspection | `native/src/ui/chip8_window.cpp` | inspector memory page | — | `test_frontends.py` | Complete | Verified migration |
| Breakpoints (editor gutter) | `native/src/ui/native_runner.cpp` | not in the CHIP-8 window (step + rewind instead) | Documented difference | — | Complete | Adapted |
| Keypad interaction | `native/src/ui/chip8_screen.cpp` | mirrored keypad, `--keys`, `--press` | X11/GTK/terminal/browser bindings | `test_frontends.py` | Complete | Verified migration |
| Timer accuracy | `chip8.cpp` | frame-based delay/sound timers | Documented in `docs/instruction-set.md` | machine tests | Complete | Verified migration |
| Graphics behaviour (wrapping, XOR, hi-res) | `chip8.cpp` | `chip8/machine.py`, `chip8/screen.py` | 1:1 | `test_emulator.py` | Complete | Verified migration |
| Sound behaviour | `native/src/ui/chip8_window.cpp` | buzzer follows sound timer | — | machine tests | Complete | Verified migration |
| Assembler diagnostics | `chip8.cpp` | `chip8/assembler.py` errors with line numbers | — | `test_assembler.py` | Complete | Verified migration |
| ROM management | `native/src/ui/chip8_library.cpp`, `chip8_archive.cpp` | `chip8 library`, `chip8/librarian.py` | — | `test_roms.py` | Complete | Verified migration |
| Example programs | `Examples/chip8/` (18) | `examples/` (18) | 16 byte-identical, 2 adapted | `test_examples.py` | Complete | Verified migration |
| CDP1802 / firmware-level execution | **not in TWU** | `chip8/cosmac1802.py`, `chip8/vip.py`, `chip8/vipfirmware.py` | New in destination | `test_cosmac1802.py`, `test_vip.py` | Complete | Verified migration (new capability) |
| Standard library and linker | **not in TWU** | `chip8/lib/*.inc`, linking in `chip8/assembler.py` | New in destination | `test_assembler.py` | Complete | Verified migration (new capability) |
| Desktop application (GTK 4) | `chip8_window.cpp` (Qt) | `chip8/gui.py`, `chip8/desktop.py` | Qt → GTK per Honey Badger standard | `test_gui.py` | Complete | Adapted |

## 2. HB-1 (1982) → Kestrel

| Source feature | Source files | Destination equivalent | Adaptation | Tests | Status | Classification |
| --- | --- | --- | --- | --- | --- | --- |
| 512-sector, 256-byte disk | `native/src/ui/retro_computer_dos.cpp`, `hb_dos.cpp` | Kestrel DOS 1.0 (512 × 256 sectors, 32-entry directory) | Format is a different, documented layout | `tests/roms.rs`, `tests/samples.rs` | Complete | Verified destination equivalent |
| Catalogue, lock bit, `INIT` twice | `retro_computer_dos.cpp` | directory + volume header; per-file `LOCK`/`UNLOCK`, and `FORMAT` asks twice | Lock bit and two-step format added to Kestrel DOS 1.0 (HB_Computers #4, #5) | `kestrel-machine` lock and format tests | Complete | Adapted |
| ROM socket | `native/src/ui/retro_computer_machine.cpp` | 16 KiB socket; BASIC, monitor, PILOT, diagnostics | Four ROMs, not ten | `tests/socket_rom.rs` | Complete | Adapted |
| Ten language ROMs | `native/src/lang/*` (via HB-1 UI) | not claimed | Ten languages remain in Time Warp Studio | language suites | N/A | Shared concept |
| Interactive prompt, direct mode | `retro_computer_ui.cpp` | Kestrel BASIC prompt | — | `tests/emulator.rs`, `tests/samples.rs` | Complete | Verified destination equivalent |
| BASIC line editor (`AUTO`, `RENUM`, `TRON`, `DELETE 20-30`) | `retro_computer_basic.cpp` | `RENUM` absent; `TRON`/`AUTO` absent | Documented as absent | `tests/samples.rs` | Not transferred | Preserved in archive |
| CRT configuration (phosphor, scanlines, vignette) | `retro_computer_settings.cpp`, `retro_settings.cpp` | 16-colour tube; no CRT costume | — | `tests/arguments.rs` | Not transferred | Preserved in archive |
| Machine voice (5 sounds, `$A005` latch) | `machine_voice.cpp` | sound register `$08`, diagnostics note | — | `tests/samples.rs` | Complete | Adapted |
| Text display, `PEEK`/`POKE` | `retro_computer_machine.cpp` | 40 × 25 tube, `PEEK`/`POKE` in bank zero | — | `tests/samples.rs` | Complete | Verified destination equivalent |
| Turtle graphics on the canvas | `native/src/canvas/`, `lang/logo.cpp` | not in Kestrel | Remains in Time Warp Studio | language suites | N/A | Shared concept |
| WARP BOARD / BBS (`DIAL`) | `native/src/ui/retro_computer_bbs.cpp`, `hb_bbs.cpp` | no modem/serial device | — | — | Not transferred | Preserved in archive |
| `SAVE MACHINE` / `LOAD MACHINE` | `retro_computer_support.cpp` | disk and tape images | Different scoping | `tests/emulator.rs` | Complete | Adapted |
| Configuration persistence | `retro_computer_settings.cpp` | settings window | — | `tests/arguments.rs` | Complete | Verified destination equivalent |
| Example programs | `Examples/hb1/` (9 + `HBWARP.dsk`) | `samples/kestrel/` (22 programs) | Rewritten for Kestrel BASIC | `tests/samples.rs` | Complete | Adapted |

## 3. HB-2 (1992) → Kestrel 16

| Source feature | Source files | Destination equivalent | Adaptation | Tests | Status | Classification |
| --- | --- | --- | --- | --- | --- | --- |
| HB-16 processor (16-bit, 24-bit) | `native/src/hb2/cpu.cpp` | 65C816 (WDC) — not binary-compatible | Design only; HB-16 preserved in archive | `kestrel16` machine tests | Complete | Adapted |
| 1 MiB RAM, banked map | `native/src/hb2/bus.cpp`, `map.hpp` | 1 MiB over banks `$00`–`$0F` | Different map, documented | `kestrel_machine` tests | Complete | Verified destination equivalent |
| Text display | `native/src/hb2/video.cpp` | 80 × 50 text tube | — | `kestrel_machine` tests | Complete | Verified destination equivalent |
| 320 × 200 × 256 bitmap, 640 × 480 × 16, DAC, blitter, 16 sprites, collision | `native/src/hb2/video.cpp` | **not present** (text only) | — | — | Not transferred | Preserved in archive |
| Four-channel PCM, waveform bank, envelopes | `native/src/hb2/audio.cpp` | **not present** (single sound register) | — | — | Not transferred | Preserved in archive |
| Pointer, joysticks, real-time clock, serial | `native/src/hb2/peripherals.cpp` | **not present** (keyboard, disk, cassette, frame counter) | — | — | Not transferred | Preserved in archive |
| HB DOS 2.0 (two drives, directories, attributes) | `native/src/hb2/dos.cpp` | Kestrel DOS 2.0 (4096 × 512 sectors, 16-entry directory) | Adapted format | `kestrel_machine` tests | Complete | Adapted |
| Cassette (`CSAVE`/`CLOAD`, checksums) | `native/src/hb2/tape.cpp` | Kestrel 16 cassette block format | — | `kestrel_machine` tests | Complete | Verified destination equivalent |
| `INT` system-call table | `native/src/hb2/hbos.cpp` | KERNAL services via I/O page and vectors | Different conventions | `kestrel_machine` tests | Complete | Adapted |
| Multitasking desktop (HB-OS, processes) | `native/src/hb2/hbos.cpp` | **not present** | — | — | Not transferred | Preserved in archive |
| Module bay (`.mod` packages) | `native/src/hb2/modules.cpp` | 128 KiB cartridge read window | Closest equivalent | `tests/cartridges.rs` | Complete | Adapted |
| Processor monitor, disassembly, `STEP`/`BREAK` | `native/src/hb2/monitor.cpp` | `kestrel_emu` session, monitor ROM | — | `tests/emulator.rs` | Complete | Adapted |
| ROM socket (nine language ROMs) | `native/src/hb2/rom.cpp` | one 64 KiB language bank (BASIC) | Nine languages remain in Studio | `tests/socket_rom.rs` | N/A | Shared concept |
| Assembly demonstrations | `Examples/hb2/` (9 `.s`) | not translated (different ISA) | Preserved in archive | `hb2_tests` (source) | Not transferred | Preserved in archive |

## 4. Shared infrastructure (not machine-specific)

These are retained in Time Warp Studio and were never candidates for migration:

| Component | Source files | Classification |
| --- | --- | --- |
| Ten language engines | `native/src/lang/{basic,focal,pilot,comal,logo,apl,scheme,rexx,smalltalk,forth}.cpp`, `native/include/timewarp/lang/*` (except `chip8.hpp`) | Shared concept |
| Expression evaluator | `native/src/evaluator.cpp`, `native/include/timewarp/expr/` | Shared concept |
| Lexer and tokens | `native/src/lexer.cpp`, `native/src/token.cpp`, `native/include/timewarp/core/` | Shared concept |
| Turtle canvas and graphics | `native/src/canvas/`, `native/include/timewarp/canvas/`, `graphics/` | Shared concept |
| Debugger and reverse execution | `native/src/debugger/`, `native/include/timewarp/debugger/` | Shared concept |
| Audio and sound | `native/src/audio/`, `native/include/timewarp/audio/` | Shared concept |
| SQL and projects | `native/src/sql/`, `native/src/project/` | Shared concept |
| Lessons and classroom | `native/src/lessons/` | Shared concept |
| API, CLI, `twc` compiler | `native/src/api/`, `native/tools/{time_warp_api,lang_cli,twc}` | Shared concept |
| The IDE | `native/src/ui/` (minus the machine windows), `native/tools/time_warp_ide.cpp` | Shared concept |
