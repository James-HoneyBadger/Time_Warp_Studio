<!-- history: all -->

# Migration Verification Report

Independent engineering review of the consolidation of the HB-1, HB-2 and CHIP-8
computer systems from Time Warp Universe into the HB Computers and COSMAC VIP
repositories. This report records what was verified against source and destination
implementations, tests and documentation, what is adapted, what is preserved, and
what remains unresolved.

It does not remove anything. Removal is a maintainer decision made after reading
this report and [the removal manifest](REMOVAL_MANIFEST.md).

---

## 1. Evidence recorded

| Item | Value |
| --- | --- |
| Source repository | `James-HoneyBadger/Time_Warp_Universe` |
| Source commit | `228796b8eb7879548c444d304ff5855209c9cd86` |
| Source release | Time Warp Universe 31.0.2 (tag `v31.0.2`, `VERSION` file `31.0.2`) |
| Source CI at head | `Release`, `Lint Docs`, `Security`, `Docs`, `WebAssembly Pages` — all green |
| Source local test | 26 of 28 CTest suites pass; 2 fail on macOS-host-only assertions (see 1.2) |
| HB Computers commit | `a2c21a6aef838747e4087a3f363161cd713f7042` (2026-11-28) |
| HB Computers tests | `cargo test --workspace --locked` — **147 passed, 0 failed** at audit; the lock and two-step `FORMAT` transfers each add a regression test (HB_Computers #4, #5) |
| COSMAC VIP (CHIP-8) commit | `f6a80969387161a5536b97e878d279d2b8e62fa9` (2026-11-28) |
| COSMAC VIP tests | `pytest` — **373 passed, 1 skipped** |

### 1.1 Destination repository identity

- The CHIP-8 repository is now the **COSMAC VIP** project in place: the same
  repository, rebranded, with the CDP1802 and the 1977 CHIP-8 interpreter as
  firmware, a linker, a standard library, twenty-three programs and a GTK 4
  desktop application, all in Python. There is no separate `COSMAC_VIP` repository;
  the rename is a rename of this repository, not a new one.
- The HB Computers repository holds the **Kestrel** (1982, MOS 6502) and the
  **Kestrel 16** (1992, WDC 65C816), both running machine-code ROMs assembled from
  source — no host-language interpreters.

### 1.2 Source baseline note (macOS host)

The project is Linux only by its own documentation. On this macOS host the build
exists and 26 of 28 suites pass. The two failing suites are platform artifacts,
not regressions introduced by migration:

- `ui_layout_tests` — 2 failures at
  `native/tests/ui_layout_panel_tests.cpp:44` (a minimum-size-hint assertion) and
  `native/tests/ui_layout_menu_tests.cpp:23` (a Qt tool-button-style assertion).
  Both depend on the host platform's fonts, metrics and Qt style defaults.
- `media_tests` — 3 failures at `native/tests/media_tests.cpp:277-279`, where a
  serial-port policy written for Linux refuses the macOS pseudo-terminal path
  (`/dev/ttys001`).

Both suites pass in the Linux `Release` CI at the same commit, so the source
baseline is intact.

---

## 2. Method

Each machine subsystem in Time Warp Universe was inventoried from the source tree
(`native/src`, `native/include`, `native/tools`, `native/tests`, `Examples`,
`docs`, `native/share`), and each feature was checked against the destination
repositories' actual source, tests and documentation rather than their READMEs.
Destination test suites were executed. The result is
[the final feature matrix](FINAL_FEATURE_MATRIX.md).

---

## 3. Verification by subsystem

### 3.1 CHIP-8 → COSMAC VIP — **verified migration, with a superset in the destination**

The destination repository carries an explicit provenance record
([`NOTICE`](https://github.com/James-HoneyBadger/CHIP-8/blob/main/NOTICE)) that
maps Time Warp Universe source files to COSMAC VIP files, states that the CHIP-8
machine is derived from the Time Warp implementation, and lists what is new.

Verified in the destination:

| Source feature | Destination evidence | Classification |
| --- | --- | --- |
| CHIP-8 interpreter (1977 opcodes, quirks) | `chip8/machine.py`, `chip8/emulator.py`; `test_emulator.py`, `test_machine.py`, `test_language.py` | Verified migration |
| SuperChip extensions (hi-res, `Dxy0`, scroll, RPL, `Fx30`, halt) | `docs/instruction-set.md`; machine tests | Verified migration |
| Two-pass assembler and ROM loader | `chip8/assembler.py`; `test_assembler.py` | Verified migration |
| Instruction stepping | transport keys, `--inspector`; `test_frontends.py` | Verified migration |
| Reverse execution (rewind) | snapshot rewind, `[`/`]`; `test_regressions.py` | Verified migration |
| Register inspection | inspector; headless `--inspector` output | Verified migration |
| Memory inspection | memory page; headless report | Verified migration |
| Keypad interaction | mirrored keypad, `--keys`, `--press` | Verified migration |
| Timer accuracy | frame-based delay/sound timers, documented | Verified migration |
| Sound behaviour | sound timer + buzzer | Verified migration |
| ROM management | `chip8 library`, ROM folder, `roms/` | Verified migration |
| Example programs | 18 listings: 16 byte-identical to `Examples/chip8`, 2 adapted (`font_and_frames.ch8`, `hires.ch8`) | Verified migration |
| Historical-vs-SuperChip-vs-modern distinction | `docs/instruction-set.md`, `docs/vip.md`, compatibility profiles | Verified migration (strengthened) |

Present in the destination but **not** in Time Warp Universe, so not a loss:

- CDP1802 processor emulation and CHIP-8 as 1802 firmware (`chip8/cosmac1802.py`,
  `chip8/vip.py`, `chip8/vipfirmware.py`).
- A linking assembler and standard library (`chip8/assembler.py` linking,
  `chip8/lib/*.inc`).
- A GTK 4 desktop application with a .desktop installer.

Breakpoints: the Time Warp CHIP-8 window deliberately has no window-level
breakpoints (it uses **Step**; gutter breakpoints belong to the editor's
whole-program run). The destination provides stepping and rewind; this is an
adapted, documented difference rather than a loss.

**Conclusion:** every CHIP-8 capability in Time Warp Universe has a verified
equivalent or superset in COSMAC VIP. No CHIP-8 feature is lost.

### 3.2 HB-1 → Kestrel (1982) — **design migration, not a code port**

The two machines are deliberately different architectures. The Time Warp HB-1 is
"a window onto the application's native engines with a very good costume on"
(`docs/hb1/inside.md`); its ten language ROMs are the C++ language engines. The
Kestrel is a real MOS 6502 running machine-code ROMs. The Kestrel mission
explicitly required retaining the Rust emulator and forbade replacing firmware
execution with host-language interpreters, so the transfer is of *designs and
behaviour*, not code.

| Source feature | Kestrel status | Classification |
| --- | --- | --- |
| 512-sector, 256-byte disk, catalogue, lock bit | Kestrel DOS 1.0: 512 × 256-byte sectors, 32-entry directory, volume header; per-file `LOCK`/`UNLOCK` and a two-step `FORMAT` | Verified destination equivalent (lock and format added in HB_Computers #4, #5) |
| ROM socket (one language at a time) | 16 KiB language socket; BASIC, monitor, PILOT, diagnostics ROMs | Adapted (4 ROMs, not 10) |
| Interactive prompt / direct mode | Kestrel BASIC prompt, monitor `HELP`-less words | Verified destination equivalent |
| BASIC line editor (`AUTO`, `RENUM`, `TRON`) | `RENUM` is explicitly absent ("no renumbering"); `TRON`/`AUTO` not present | Intentionally preserved in archive |
| CRT configuration (phosphor, scanlines, vignette) | Kestrel has 16 colours; no phosphor/scanline CRT costume | Preserved in archive (TWU-only UI) |
| Machine voice (five system sounds, `$A005` latch) | Kestrel has a sound register (`$08`) and diagnostics note | Adapted |
| Text and graphics facilities | Kestrel is a 40 × 25 text tube; no turtle canvas | Preserved in archive (language canvas stays in Studio) |
| WARP BOARD / BBS (`DIAL`) | No modem or serial device in the Kestrel I/O page | Preserved in archive (not migrated) |
| Ten language ROMs | Not claimed; the Kestrel has four ROMs and says so | Shared concept — ten languages remain in Time Warp Studio |
| `SAVE MACHINE` whole-machine image | Kestrel has disk and tape images, not a whole-machine JSON | Adapted |
| Configuration persistence | Settings window persists preferences | Verified destination equivalent |

The Kestrel is not a drop-in replacement for the HB-1: it is the canonical 1982
machine, and the HB-1's distinctive teaching features that the Kestrel does not
adopt remain recoverable in the Time Warp Universe archive.

### 3.3 HB-2 → Kestrel 16 (1992) — **design migration with documented gaps**

The HB-2's HB-16 instruction set (16-bit data, 24-bit addressing) and the Kestrel
16's 65C816 are not binary-compatible; the mission required transferring designs,
behaviour and algorithms, and forbade pretending HB-16 binaries run on a 65C816.

| Source feature | Kestrel 16 status | Classification |
| --- | --- | --- |
| 1 MiB RAM, banked memory map | 1 MiB over banks `$00`–`$0F` | Verified destination equivalent |
| Text display | 80 × 50 text tube | Verified destination equivalent |
| DOS: directories, files, timestamps, attributes | Kestrel DOS 2.0: 4096 × 512-byte sectors, 16-entry directory, volume map | Adapted |
| Cassette (`CSAVE`/`CLOAD`, checksums) | Kestrel 16 cassette block format | Verified destination equivalent |
| Processor monitor, disassembly, memory inspection | `kestrel_emu` session, monitor registers | Adapted |
| ROM socket / language bank | one 64 KiB language bank (BASIC) | Adapted |
| 320 × 200 × 256 bitmap, 640 × 480 × 16, DAC, blitter, sprites, collision | **Not present** — Kestrel 16 is text only | Intentionally preserved in archive |
| Four-channel PCM audio, waveform bank, envelopes | **Not present** — single sound register | Intentionally preserved in archive |
| Pointer, joysticks, real-time clock, serial port | **Not present** — keyboard, disk, cassette, frame counter only | Intentionally preserved in archive |
| Multitasking desktop (HB-OS, 8 processes, windows) | **Not present** — no process model | Intentionally preserved in archive |
| Module bay (`.mod` packages) | Cartridges (128 KiB read window) are the closest equivalent | Adapted |
| System-call conventions (`INT` services) | KERNAL services via I/O page and vectors | Adapted |

The Kestrel 16 does not adopt the HB-2's bitmap graphics, sampled audio, pointer
or multitasking desktop. Those subsystems are preserved in the Time Warp Universe
archive and are documented as limitations of the destination rather than silently
dropped.

---

## 4. Archival branch and tag

The original consolidation plan called for a preservation branch and an annotated
archival tag. At the time of the audit neither existed; they have since been
created and pushed, pinned to the pre-consolidation release:

- Branch `archive/time-warp-universe` at `228796b8` (Release 31.0.2).
- Annotated tag `archive/time-warp-universe-31.0.2` at `228796b8`, recording that
  this snapshot is the source of record for the HB-1, HB-2 and CHIP-8 systems.

Both are new refs in the `archive/` namespace; no existing branch or tag was
overwritten or force-pushed. The source remains recoverable from `main` as well.

---

## 5. Licensing and source provenance

### 5.1 Time Warp Universe

- Repository `LICENSE` is **AGPL-3.0** (the project moved from MIT to AGPLv3 at
  release 29.0.0, per `README.md`).
- The machine sources carry mixed SPDX headers: 56 machine files are
  `SPDX-License-Identifier: MIT`, 5 are `AGPL-3.0-only`. The repository licence
  and the per-file headers disagree.

### 5.2 COSMAC VIP (CHIP-8)

- `LICENSE` is MIT; `NOTICE` states the program "is derived from the CHIP-8
  machine in Time Warp Studio ... which is MIT licensed" and provides a
  source-to-destination table. It references the renamed `Time_Warp_Studio` URL.
- Sixteen of eighteen example listings are byte-identical to
  `Examples/chip8/*.ch8`; the NOTICE declares them copied.

### 5.3 HB Computers

- `LICENSE` is MIT. The repository contains no `NOTICE` attributing code to Time
  Warp Universe; its "migration" references concern its own earlier C++/Qt to
  Rust/egui history, not Time Warp Universe. Because the Kestrel machines are
  reimplementations (different processors, different languages) rather than code
  ports, this is acceptable, but the absence of an attribution statement should be
  corrected by the maintainer for completeness.

### 5.4 Findings requiring a maintainer decision

1. The AGPL repository licence versus MIT per-file SPDX headers in the machine
   sources must be reconciled before the machine code is removed or further
   redistributed, and the COSMAC VIP `NOTICE`'s "MIT licensed" statement should be
   confirmed against that decision. The precise census and the options are in
   [LICENSE_REVIEW.md](LICENSE_REVIEW.md).
2. HB Computers should add a short provenance note acknowledging the HB-1 and
   HB-2 designs as the source of the Kestrel family's concepts.

---

## 6. Migration gaps

| Gap | Severity | Resolution |
| --- | --- | --- |
| No archival branch or tag in Time Warp Universe | High | **Resolved** — `archive/time-warp-universe` branch and annotated tag `archive/time-warp-universe-31.0.2` created and pushed at `228796b8` |
| No `docs/migration/` inventory in the source tree | Medium | This report and its siblings are the inventory |
| AGPL vs MIT SPDX inconsistency | High | Maintainer decision — see [LICENSE_REVIEW.md](LICENSE_REVIEW.md) |
| HB Computers has no TWU attribution | Low | Add a provenance note |
| HB-1 features not in Kestrel (WARP BOARD, machine voice, CRT costume, `RENUM`) | Medium | Preserved in archive; documented as destination limitations |
| HB-2 graphics/audio/multitasking not in Kestrel 16 | Medium | Preserved in archive; documented as destination limitations |

No unexplained feature loss was found: every feature is either verified in a
destination, adapted with documented differences, or intentionally preserved in
the Time Warp Universe archive.

---

## 7. Shared infrastructure is correctly classified

The ten classic language engines and the shared machinery that supports them are
machine-independent and remain in Time Warp Studio. The audit confirms:

- `native/src/lang/` holds the ten engines plus `chip8.cpp`; only `chip8.cpp` and
  `native/include/timewarp/lang/chip8.hpp` are machine-specific.
- The expression evaluator (`native/src/evaluator.cpp`,
  `native/include/timewarp/expr/`), the lexer/token layer, the turtle canvas, the
  debugger, the audio and SQL facilities, the REPL, the project system, the
  classroom tools and the lessons are shared and are **not** classified as
  machine-specific anywhere in this audit.
- The language registry (`native/include/timewarp/lang/registry.hpp`) holds
  exactly the ten languages; CHIP-8 is not a row in it, so its removal does not
  touch the registry.

See [RETAINED_COMPONENTS.md](RETAINED_COMPONENTS.md) for the exact list.

---

## 8. Conclusion and stop condition

The destination projects are genuine and pass their test suites (COSMAC VIP: 373
tests; HB Computers: 147 tests). The CHIP-8 migration is complete and
well-evidenced. The HB-1 → Kestrel and HB-2 → Kestrel 16 transfers are design
migrations whose differences are documented, with several HB-1 and HB-2 features
intentionally retained in the archive rather than reimplemented.

The stop condition is met: **nothing has been removed**. The archival branch and
tag now exist, and removal is blocked on one remaining maintainer decision —
reconciling the licence inconsistency, which
[LICENSE_REVIEW.md](LICENSE_REVIEW.md) sets out. The removal manifest below
identifies exactly what may be removed once that decision is made.
