<!-- history: all -->

# Licence and Provenance Review

A factual record of the licensing state of the machine-specific sources in Time
Warp Universe and the attribution in the destination repositories. This review
records what is; it does not change any licence header.

**Resolution (32.0.0).** The maintainer standardised on AGPL-3.0-only. The
machine sources that carried `MIT` headers were removed with the machines, so the
inconsistency this review recorded no longer exists: every source file remaining
in the tree carries `SPDX-License-Identifier: AGPL-3.0-only`, matching the
repository `LICENSE` and the Flatpak metadata. The sections below stand as the
record of what was found before that resolution.

## 1. Repository licence

Time Warp Universe's [`LICENSE`](../../LICENSE) is the **GNU Affero General Public
Licence, version 3** (AGPL-3.0). The project moved from MIT to AGPLv3 at release
29.0.0, recorded in [`README.md`](../../README.md).

## 2. Per-file licence headers in the machine sources

The machine sources carry mixed SPDX identifiers. The census below covers the
HB-1, HB-2 and CHIP-8 source, header, UI and tool files.

| SPDX identifier | Count | Meaning |
| --- | --- | --- |
| `SPDX-License-Identifier: MIT` | 57 | MIT-licensed source file |
| `SPDX-License-Identifier: AGPL-3.0-only` | 5 | AGPL-3.0 source file |

The five AGPL-3.0-only files are:

- `native/tools/time_warp_hb1.cpp`
- `native/tools/time_warp_hb2.cpp`
- `native/tools/time_warp_chip8.cpp`
- `native/src/ui/retro_computer_support.cpp`
- `native/src/ui/chip8_text.cpp`

Every other machine file — the whole of `native/src/hb2/`, the HB-2 headers, the
CHIP-8 engine (`native/src/lang/chip8.cpp`, `native/include/timewarp/lang/chip8.hpp`)
and the remaining CHIP-8 and retro-computer UI files — carries `MIT`.

This split is the inconsistency: the repository as a whole is AGPL-3.0, but the
great majority of the machine-specific source files are individually marked MIT.

## 3. What this means for the destinations

### 3.1 COSMAC VIP (the CHIP-8 repository)

The destination is **MIT** and its [`NOTICE`](https://github.com/James-HoneyBadger/CHIP-8/blob/main/NOTICE)
states the program "is derived from the CHIP-8 machine in Time Warp Studio …
which is MIT licensed", with a source-to-destination table.

The files the `NOTICE` maps to the machine core are individually MIT-marked in the
source:

| Source file | SPDX | Destination |
| --- | --- | --- |
| `native/src/lang/chip8.cpp` | MIT | `chip8/machine.py` |
| `native/include/timewarp/lang/chip8.hpp` | MIT | `chip8/machine.py`, `chip8/constants.py` |
| `native/src/ui/chip8_emulator.cpp` | MIT | `chip8/emulator.py` |
| `native/src/ui/chip8_screen.cpp` | MIT | `chip8/frontend_terminal.py`, `chip8/frontend_x11.py` |
| `native/src/ui/chip8_text.cpp` | **AGPL-3.0-only** | keypad mapping, colours (frontends) |

The one AGPL-marked file, `chip8_text.cpp`, is the keypad/colour mapping rather
than the instruction semantics. Whether its text and colour tables are
copyrightable expression that survived into the MIT destination is a judgement for
the maintainer; the safe reading is that the destination's frontend was written
afresh, but the `NOTICE` should not describe the source wholesale as MIT while
`chip8_text.cpp` is marked AGPL.

### 3.2 HB Computers (the Kestrel repositories)

The destination is **MIT** and carries no `NOTICE` attributing code to Time Warp
Universe. Its `development-history.md` refers to its own earlier C++/Qt to
Rust/egui migration, not to Time Warp Universe. Because the Kestrel and Kestrel 16
are reimplementations on different processors (MOS 6502 and WDC 65C816, not the
HB-1's engine abstraction or the HB-2's HB-16), no code was copied, and the
absence of a `NOTICE` is not a licence violation. It is, however, a provenance gap:
a short acknowledgement that the HB-1 and HB-2 designs are the source of the
Kestrel family's concepts would make the relationship explicit.

## 4. Recommendation

This review does not decide the licence; it presents the options for the
maintainer, each of which is a small mechanical change:

1. **Standardise the machine sources to AGPL-3.0-only** to match the repository
   `LICENSE`, then re-examine the COSMAC VIP `NOTICE` (its "MIT licensed" statement
   would no longer hold for the source, and the destination would need the
   derivation reviewed).
2. **Standardise the machine sources to MIT** and record a note in the repository
   `LICENSE` that the machine subsystems were retained under MIT at the time of the
   architectural break, keeping the COSMAC VIP `NOTICE` accurate.
3. **Do nothing to the headers** and correct only the COSMAC VIP `NOTICE` to say
   "MIT-marked source files; one UI helper (`chip8_text.cpp`) is AGPL-3.0-only",
   reflecting the actual state.

Option 3 is the least invasive and matches the evidence gathered here. Whatever is
chosen should be applied in one commit and noted in `docs/project/history.md`.

## 5. Provenance summary

| Repository | Licence | Attribution to Time Warp Universe |
| --- | --- | --- |
| Time Warp Universe | AGPL-3.0 (repo), MIT/AGPL mixed headers in machine sources | — |
| COSMAC VIP (CHIP-8) | MIT | Explicit `NOTICE` with a source-to-destination table |
| HB Computers | MIT | None; reimplementation, no code copied |

The CHIP-8 migration is the only one that copied source files and documentation;
its provenance is the only one that must be reconciled with the source headers
before removal proceeds.
