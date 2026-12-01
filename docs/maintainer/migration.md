# Migration Guide

What changed in the 32.0.0 release, what was deliberately kept, and where the
removed computer systems went. This is the guide for a user or a maintainer who
upgraded from a Time Warp Universe release.

## The rename

The product returns to its original identity: **Time Warp Studio**. The name
change is a display change — the window title, the About box, the desktop entry,
the Flatpak display name, the banner and the documentation all say Time Warp
Studio.

The change is cosmetic on purpose. Nothing a user has made or configured moves,
and no migration step is required.

## What was kept, and why

These identifiers are compatibility identifiers: changing them would break an
in-place upgrade or an existing integration for no user-visible benefit. They are
kept deliberately and documented here so a reader does not mistake them for
oversights.

| Identifier | Value | Why it stays |
| --- | --- | --- |
| Settings scope | `~/.config/TimeWarpUniverse/TimeWarpUniverse.conf` | An upgrade keeps every theme, recent file, window layout and preference without a migration step |
| User data directory | `~/.time_warp` (or `$TIME_WARP_DATA_DIR`) | Projects, lesson progress, notebooks and exports belong to the user, not to a name |
| Package name | `time-warp-universe` | A `.deb` or `.rpm` built under the new name would not upgrade the old one |
| Flatpak application id | `org.honeybadger.TimeWarpUniverse` | The Flatpak id is the stable key the sandbox and the data paths hang from |
| Executable names | `time_warp_ide`, `time_warp_check`, `time_warp_gates`, `time_warp_api`, `time_warp_learn`, `time_warp_teach`, `twc` | Scripts and the build tree call them by name |
| Release artifact names | `Time_Warp_Universe-<version>-…` | The release page and install instructions name them; renaming the artifacts breaks bookmarks and scripts |
| Repository URL | `github.com/James-HoneyBadger/Time_Warp_Studio` | Canonical repository name; the old GitHub repository URL redirects. GitHub Pages uses the new path; update external embeds. |

## What was removed

The three computer systems moved out of the application:

| System | Destination |
| --- | --- |
| HB-1 (1982) | [HB Computers](https://github.com/James-HoneyBadger/HB_Computers) — the Kestrel |
| HB-2 (1992) | [HB Computers](https://github.com/James-HoneyBadger/HB_Computers) — the Kestrel 16 |
| CHIP-8 and SuperChip | [COSMAC VIP](https://github.com/James-HoneyBadger/CHIP-8) |

The complete 31.0.2 implementations are preserved in the
`archive/time-warp-universe` branch and the annotated tag
`archive/time-warp-universe-31.0.2` of this repository. The per-feature transfer
and its evidence are in [the migration audit](../migration/VERIFICATION_REPORT.md).

## What the Studio keeps

Everything a language program could do without a simulated computer remains:

- The ten language engines and the shared interpreter loop
- `PEEK`, `POKE`, `STICK`, `STRIG` and `SYS` in a language's own address space
- Sound (`SOUND`, `PLAY`), the turtle canvas, sprites and pixel read-back
- The debugger and reverse execution, the REPL, projects, SQLite, the curriculum,
  notebooks, the JSON-RPC API, `twc`, and the WebAssembly edition

## Compatibility changes

- `.ch8`, `.c8`, `.rom` and `.bin` documents no longer open as CHIP-8 programs in
  the editor; the COSMAC VIP project owns them.
- The **Tools** menu is gone: its only entries launched the three machine
  applications.
- `time_warp_check --language chip8` no longer exists; the ten language keys are
  unchanged.
- The `?machine=` deep-link parameter no longer parses.

Nothing else changed: the ten languages, their files and their semantics are the
same ones the 31.0.2 release shipped.
