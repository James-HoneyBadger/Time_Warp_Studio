<!-- history: all -->

# Removal Manifest

Exact files and build targets that may be removed from Time Warp Universe **after**
the maintainer approves this report and resolves the remaining blocker recorded in
[VERIFICATION_REPORT.md](VERIFICATION_REPORT.md): the AGPL-versus-MIT licence
inconsistency, set out in [LICENSE_REVIEW.md](LICENSE_REVIEW.md). The archival
branch (`archive/time-warp-universe`) and annotated tag
(`archive/time-warp-universe-31.0.2`) already exist and pin the pre-consolidation
release.

Nothing below has been removed. This manifest is the proposed scope of removal,
not a change already made.

## 1. CHIP-8 and SuperChip

### Sources

- `native/src/lang/chip8.cpp`
- `native/include/timewarp/lang/chip8.hpp`
- `native/tools/time_warp_chip8.cpp`
- `native/src/ui/chip8_archive.cpp`
- `native/src/ui/chip8_emulator.cpp`
- `native/src/ui/chip8_library.cpp`
- `native/src/ui/chip8_screen.cpp`
- `native/src/ui/chip8_text.cpp`
- `native/src/ui/chip8_window.cpp`
- `native/include/timewarp/ui/chip8_archive.hpp`
- `native/include/timewarp/ui/chip8_emulator.hpp`
- `native/include/timewarp/ui/chip8_library.hpp`
- `native/include/timewarp/ui/chip8_screen.hpp`
- `native/include/timewarp/ui/chip8_text.hpp`
- `native/include/timewarp/ui/chip8_window.hpp`

### Data

- `native/share/chip8_archive.json`

### Tests

- `native/tests/chip8_engine_tests.cpp`
- `native/tests/chip8_emulator_tests.cpp`
- `native/tests/lang_chip8_assembler_tests.cpp`
- `native/tests/lang_chip8_machine_tests.cpp`

### Examples and documentation

- `Examples/chip8/` (18 listings)
- `docs/chip8/` (`assembly.md`, `enhancements.md`, `instruction-set.md`, `README.md`)
- `docs/tutorials/chip8.md`

### Packaging

- `packaging/linux/time-warp-chip8.desktop`

## 2. HB-1 (1982)

### Sources

- `native/tools/time_warp_hb1.cpp`
- `native/src/ui/retro_computer_basic.cpp`
- `native/src/ui/retro_computer_bbs.cpp`
- `native/src/ui/retro_computer_boot.cpp`
- `native/src/ui/retro_computer_dos.cpp`
- `native/src/ui/retro_computer_internal.hpp`
- `native/src/ui/retro_computer_machine.cpp`
- `native/src/ui/retro_computer_settings.cpp`
- `native/src/ui/retro_computer_support.cpp`
- `native/src/ui/retro_computer_ui.cpp`
- `native/src/ui/retro_settings.cpp`
- `native/src/ui/hb_bbs.cpp`
- `native/src/ui/hb_clock.cpp`
- `native/src/ui/hb_dos.cpp`
- `native/src/ui/hb_memory.cpp`
- `native/src/ui/hb_tube.cpp`
- `native/src/ui/machine_image.cpp`
- `native/src/ui/machine_voice.cpp`
- `native/include/timewarp/ui/retro_computer.hpp`
- `native/include/timewarp/ui/retro_settings.hpp`
- `native/include/timewarp/ui/hb_bbs.hpp`
- `native/include/timewarp/ui/hb_clock.hpp`
- `native/include/timewarp/ui/hb_dos.hpp`
- `native/include/timewarp/ui/hb_memory.hpp`
- `native/include/timewarp/ui/hb_tube.hpp`
- `native/include/timewarp/ui/machine_image.hpp`
- `native/include/timewarp/ui/machine_voice.hpp`

### Tests

- `native/tests/retro/` (the whole directory)
- `native/tests/retro_basic_tests.cpp`
- `native/tests/retro_boot_tests.cpp`
- `native/tests/retro_computer_tests.cpp`
- `native/tests/retro_config_tests.cpp`
- `native/tests/retro_dos_tests.cpp`
- `native/tests/retro_hardware_tests.cpp`
- `native/tests/retro_image_tests.cpp`
- `native/tests/retro_memory_tests.cpp`

### Examples and documentation

- `Examples/hb1/` (9 programs + `HBWARP.dsk`)
- `docs/hb1/` (`bbs.md`, `config.md`, `enhancements.md`, `hb-dos.md`, `inside.md`,
  `model-92.md`, `README.md`, `roms.md`)

### Packaging

- `packaging/linux/time-warp-hb1.desktop`

## 3. HB-2 (1992)

### Sources

- `native/src/hb2/` (the whole directory: `asm.cpp`, `audio.cpp`, `bus.cpp`,
  `cpu.cpp`, `device.cpp`, `dos.cpp`, `hbos.cpp`, `machine.cpp`, `modules.cpp`,
  `monitor.cpp`, `peripherals.cpp`, `rom.cpp`, `shell.cpp`, `tape.cpp`,
  `video.cpp`)
- `native/include/timewarp/hb2/` (the whole directory)
- `native/tools/time_warp_hb2.cpp`
- `native/src/ui/hb2_window.cpp`
- `native/include/timewarp/ui/hb2_window.hpp`

The `retro_computer_*.cpp` and `machine_*.cpp` files listed under HB-1 are shared
between the two machines and are removed with them.

### Tests

- `native/tests/hb2_tests.cpp`
- `native/tests/ui_layout_hb2_tests.cpp`

### Examples and documentation

- `Examples/hb2/` (9 assembly listings)
- `docs/hb2/` (`instruction-set.md`, `README.md`)

### Packaging

- `packaging/linux/time-warp-hb2.desktop`

## 4. Build targets to delete

In `native/cmake/libraries.cmake`:

- `timewarp_chip8_engine` (the `add_library` at line 293) and its alias
- `timewarp_hb2` (the `add_library` at line 305) and its alias
- `chip8_engine_tests` (line 351)
- `hb2_tests` (line 362)
- the `lang_tests` source references to CHIP-8, if any

In `native/cmake/libraries-qt.cmake`:

- `time_warp_chip8` (line 728)
- `time_warp_hb1` (line 732)
- `time_warp_hb2` (line 736)
- `chip8_emulator_tests` (line 742)
- `retro_computer_tests` (line 752)
- any retro/`hb2_window`/chip8 UI sources listed in the Qt library target

In `native/cmake/packaging.cmake` and `native/cmake/wasm.cmake`:

- the desktop-file and icon entries for the three machine applications
- the WASM module references to the machine windows, if any

## 5. Files to edit, not delete

These remain but must lose their machine references:

- `native/src/ui/main_window_menus.cpp` — remove **Tools > HB-1**, **HB-2**,
  **CHIP-8 Emulator** menu entries and their accelerators.
- `native/src/ui/main_window_run.cpp`, `native/src/ui/main_window_session.cpp`,
  `native/src/ui/native_runner.cpp`, `native/src/ui/deeplink.cpp` — remove the
  CHIP-8 run mode and `.ch8` handling; keep `.ch8` out of the language mapping.
- `native/src/ui/language.cpp` — no change needed to the registry itself (CHIP-8
  is not a registry row), but remove any CHIP-8 extension mapping.
- `native/share/counts.txt` — update `suites`, `smoke`, `examples` and
  `command-rows` after the machine tests and examples are gone.
- `native/share/unbuilt.txt` — no change expected.
- `README.md`, `docs/INDEX.md`, `docs/MACHINES.md` (delete), `docs/user/`,
  `docs/maintainer/` — remove machine sections and correct every numerical count
  (`make doc-claims` must pass after the edit).
- `.github/copilot-instructions.md` — correct the example and machine counts.
- `packaging/flatpak/org.honeybadger.TimeWarpUniverse.metainfo.xml` — remove the
  three machine application entries.

## 6. What this manifest deliberately leaves alone

See [RETAINED_COMPONENTS.md](RETAINED_COMPONENTS.md). In short: the ten language
engines, the expression evaluator, the lexer, the turtle canvas, the debugger,
the audio and SQL libraries, the lessons and classroom tools, the project system,
the API, the CLI tools, `twc`, and the IDE itself are untouched.
