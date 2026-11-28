<p align="center"><img src="hb-classic-banner.svg" alt="Time Warp Universe — Classic languages and virtual computers; Honey Badger Universe" width="960"></p>

# Time Warp Universe

**Explore the evolution of personal computing — from the smallest virtual machine to a home computer, a 1990s workstation, and ten classic programming languages.**

Time Warp Universe is a working collection of computing environments, not merely
an IDE with retro styling. It brings together historical language runtimes, an
implementation of the CHIP-8 virtual machine, and two original fictional
computer systems from an alternative history of personal computing. Write a
program, boot a computer, experiment with its memory and storage, or trace the
instructions of a processor.

[![Languages](https://img.shields.io/badge/languages-10-blue)](#the-ten-languages)
[![Platform](https://img.shields.io/badge/platform-Linux-green)](docs/user/getting-started.md)
[![License: AGPL v3](https://img.shields.io/badge/License-AGPL_v3-blue.svg)](LICENSE)
[![Version](https://img.shields.io/badge/Version-31.0.0-orange)](https://github.com/James-HoneyBadger/Time_Warp_Universe)

## Explore the universe

| Environment | What you can explore |
| --- | --- |
| [CHIP-8 — 1977](docs/chip8/README.md) | A compact historical virtual machine: registers, memory, opcodes, graphics, timers and a keypad. |
| [HB-1 — an alternative 1982](docs/hb1/README.md) | A fictional home computer with ten language ROMs, a configurable CRT, interactive prompt and HB DOS 1.0. |
| [HB-2 Model 92 — an alternative 1992](docs/hb2/README.md) | A fictional workstation with its own HB-16 processor, bus, video and audio hardware, storage and multitasking environment. |
| [Language studio](docs/user/the-ide.md) | Ten native interpreters, a shared programming environment, debugger, turtle graphics and project tools. |
| [Learning laboratory](docs/lessons/README.md) | Executable lessons, examples, notebooks and language tutorials for learning by experimentation. |

The HB-1 and HB-2 are original software computer designs, not emulations of
historical commercial hardware. CHIP-8, by contrast, is an implementation of
a historical virtual machine. Each machine runs as its own application; the
IDE is another way to explore the shared language engines, not the entire
universe.

## The three machines

### CHIP-8 — 1977: computing in four kilobytes

A small virtual machine makes the fundamentals visible: sixteen registers,
a stack, timers, sixteen keys and a 64 × 32 monochrome display. Assemble a
listing, run a ROM, inspect memory, step through instructions or experiment
with SuperChip high-resolution graphics. A dedicated machine window provides
live keyboard input and sound.

Start with **Tools > CHIP-8 Emulator…** (`Ctrl+Shift+M`) or the
`time_warp_chip8` executable.

[Machine manual](docs/chip8/README.md) ·
[Assembler](docs/chip8/assembly.md) ·
[Instruction set](docs/chip8/instruction-set.md) ·
[Hands-on tutorial](docs/tutorials/chip8.md)

### HB-1 — 1982: the home computer that never was

Imagine a home computer with one ROM socket and ten interchangeable language
environments instead of a single dialect of BASIC. Switch ROMs, work at a
persistent prompt, write programs, draw on the graphics display, and manage
a finite disk using HB DOS 1.0. Its CRT appearance is configurable, and its
period-inspired controls sit over the native language engines and modern
debugging facilities.

```text
*** HB-1 ***
BASIC V2.0 ROM  ·  64K RAM SYSTEM
(C) 1982 HB SYSTEMS  ·  BASIC INTERPRETER
HB DOS 1.0  ·  VOLUME HBWARP
SYSTEM READY
READY.
```

The 64K model is a deliberate abstraction over native engines rather than a
cycle-accurate hardware emulator. The disk models 512 sectors of 256 bytes
and retains its contents in a portable JSON image.

Start with **Tools > HB-1 Computer…** (`Ctrl+Alt+W`) or
`time_warp_hb1`.

[Owner's manual](docs/hb1/README.md) · [ROM library](docs/hb1/roms.md) ·
[HB DOS](docs/hb1/hb-dos.md) · [WARP BOARD](docs/hb1/bbs.md) ·
[Inside the machine](docs/hb1/inside.md)

### HB-2 Model 92 — 1992: a computer architecture of its own

Ten years later in the fictional HB Systems timeline, the HB-2 moves beyond
the HB-1's language-driven abstraction. It implements a processor and a
machine bus, with addressable memory and peripherals. Assembly programs can
operate on the machine's actual emulated devices.

| Subsystem | HB-2 specification |
| --- | --- |
| Processor | HB-16: 16-bit data, 24-bit addressing, eight registers, counted cycles |
| Memory | 1 MiB RAM; compatibility memory map in MODE 0 |
| Video | Text, 320 × 200 × 256 and 640 × 480 × 16 modes; blitter and 16 sprites |
| Audio | Four channels of 8-bit PCM, waveform bank and envelopes |
| Peripherals | Pointer, joysticks, real-time clock and serial port |
| Storage | HB DOS 2.0, two drives, directories, sector map and cassette |
| Software | Monitor, prompt, assembly language, nine language ROM engines and a multitasking desktop |

Explore the memory map, assemble a program, manipulate video or sound, or
watch multiple tasks make progress. The [Model 92 proposal](docs/hb1/model-92.md)
documents the design that became the implemented machine.

Start with **Tools > HB-2 Model 92…** (`Ctrl+Alt+2`) or
`time_warp_hb2`.

[Owner's manual](docs/hb2/README.md) ·
[HB-16 instruction set](docs/hb2/instruction-set.md) ·
[Assembly examples](Examples/hb2/)

For a comparison of all three systems and their shared implementation, see
[The machines](docs/MACHINES.md).

## Choose an expedition

| If you want to… | Start here |
| --- | --- |
| Understand how a tiny processor-like virtual machine executes instructions | Step through a CHIP-8 listing and inspect registers. |
| Revisit interactive home computing | Boot HB-1, select a language ROM and experiment at the prompt. |
| Explore computer architecture and systems programming | Open HB-2 and work through its assembly examples and memory map. |
| Compare programming paradigms | Try the ten language tutorials and run equivalent programs. |
| Teach programming or computing history | Use the curriculum, examples, notebooks and debugger. |
| Embed or automate a language engine | Explore the C++ libraries, compiler and JSON-RPC API. |

## Quick start (no compile)

Each [release](https://github.com/James-HoneyBadger/Time_Warp_Universe/releases/latest)
carries a built application for Linux with the Qt runtime inside it: no compiler, no
package manager, and no Qt to fetch. The AppImage is the shortest path.

```bash
chmod +x Time_Warp_Universe-*-x86_64.AppImage
./Time_Warp_Universe-*-x86_64.AppImage
```

The `.deb`, `.rpm`, Flatpak bundle and tarball that ship in the same release are in the
[install table](#install) below. The project is Linux only -- there is no Windows or macOS
build and no installer for either -- and it also builds for the browser, the same
application compiled to WebAssembly, which [the WebAssembly
guide](docs/maintainer/wasm.md) describes.

## Install

| You have | Take | Then |
| --- | --- | --- |
| a Linux desktop, nothing to install | `Time_Warp_Universe-<version>-x86_64.AppImage` | Make it executable and run it. No root access, no package manager, no Qt to fetch. |
| any distribution, sandboxed with its own Qt | `Time_Warp_Universe-<version>-x86_64.flatpak` | `flatpak install ./Time_Warp_Universe-<version>-x86_64.flatpak`, then run **Time Warp Universe** from the menu. |
| Ubuntu, Debian, Mint or Pop!_OS | `time-warp-universe_<version>_amd64.deb`, or `_arm64.deb` | `sudo apt install ./time-warp-universe_<version>_amd64.deb` |
| Fedora, RHEL or openSUSE | `time-warp-universe-<version>-1.x86_64.rpm`, or `.aarch64.rpm` | `sudo dnf install ./time-warp-universe-<version>-1.x86_64.rpm` |
| any other Linux, or arm64 | `time-warp-universe-<version>-linux-<arch>.tar.gz` | `tar -xzf … -C / --strip-components=1` |

`uname -m` reports the architecture, `x86_64` or `aarch64`.

[Getting started](docs/user/getting-started.md) covers the full procedure, the build
requirements and what to do when a build fails.

## The language studio

Ten classic languages from the 1964–1980 period run as native libraries inside the
C++20 / Qt 6 programming environment. Each retains its own execution model and
language semantics while sharing editing, debugging, graphics and project tools.

## The ten languages

Every command is listed in the [language reference](docs/languages/reference.md), and the
command gate exercises each row of it on every push. Each language has a
[tutorial](docs/languages/tutorials/).

| Language | Paradigm | Era | Execution |
| --- | --- | --- | --- |
| **BASIC** | Imperative, educational | 1964 | Line by line |
| **APL** | Array, notation as tool | 1966 | Line by line |
| **Logo** | Turtle graphics, educational | 1967 | Whole program |
| **PILOT** | Computer-aided instruction | 1969 | Line by line |
| **FOCAL** | Formula calculator, teaching | 1969 | Line by line |
| **Forth** | Stack, dictionary of words | 1970 | Whole program |
| **Scheme** | Functional, Lisp dialect | 1975 | Whole program |
| **COMAL** | Structured BASIC, educational | 1979 | Line by line |
| **REXX** | Scripting, string processing | 1979 | Line by line |
| **Smalltalk** | Object-oriented, messages | 1980 | Whole program |

The Execution column says how the engine runs a program, and that decides what the
debugger can do. A line-by-line language is called by the shared loop once per statement,
so a pause lands between statements and profiling counts per line. A whole-program
language runs its own loop and chooses where a pause may land: at the end of a Logo
statement, at a Smalltalk message send, at a Forth token.

---

## Studio and research tools

| Capability | What it covers |
| --- | --- |
| **Editor and console** | Gutter, current line, syntax colouring, find and replace, find in files, snippets, outline, code formatting, live lint, autosave, version history, two panes side by side |
| **Turtle canvas** | The drawing as it is made, with zoom, pan, grid and auto-fit; a scrubber that replays it stroke by stroke; GIF recording; PNG, JPEG, BMP and SVG export |
| **Debugger, in all ten** | Breakpoints in the gutter, continue, pause, step in, over and out, watch expressions, data breakpoints, a Variables panel and a telemetry HUD |
| **REPL bar** | A persistent session in the current language, with the bindings that language keeps |
| **Projects** | `.twproject` files that group programs without moving them on disk |
| **SQL** | A SQLite database tab, and a `SQL` statement in eight of the ten languages |
| **Teaching** | 20 lessons with 60 checkpoints, checked by running the learner's program; rosters, handouts and marking |
| **Appearance** | 35 themes including the retro CRT sets, a high-contrast variant of each, text at 100%, 125% or 150%, focus and presentation modes |
| **Automation** | JSON-RPC over stdin and stdout, a standalone compiler, scriptable screenshots and exports |

The manual is in four parts:

| You are | Read |
| --- | --- |
| **Using the application** | [Getting started](docs/user/getting-started.md), then [the IDE](docs/user/the-ide.md) |
| **Learning or teaching a language** | [The ten languages](docs/languages/README.md), the [reference](docs/languages/reference.md) and the [curriculum](docs/lessons/README.md) |
| **Working on the code** | [Architecture](docs/maintainer/architecture.md), [decisions](docs/maintainer/decisions.md), [testing](docs/maintainer/testing.md) |
| **Following the project** | [Roadmap](docs/maintainer/roadmap.md), [history](docs/project/history.md), [support](.github/SUPPORT.md) |

[docs/INDEX.md](docs/INDEX.md) is the complete map of the documentation, and it is also
the table of contents of **Help > Documentation** in the application: the help inside the
application is built from the same files as the manuals in the tree.

---

## What ships with it

- **77 example programs** across the ten languages, plus eighteen CHIP-8 listings and nine
  HB-2 assembly programs, each run by a gate. The nine HB-1 programs are among the 77, in
  the machine's BASIC and Logo ROMs. **File > Examples
  Gallery…** lists them with the drawing each program makes; the picture is the program
  run headlessly, not a stored image. The catalogue is
  [Examples/CATALOG.md](Examples/CATALOG.md).
- **20 lessons with 60 checkpoints**, two per language, each checked by running the
  learner's program: `PRINT 6 * 7` and `PRINT 42` pass the same checkpoint, and a drawing
  checkpoint cannot be met by printing a description of a drawing.
- **Notebooks**: prose and programs in one `.twnb` file. A cell is text or a program in a
  language, and **Run** shows its output and its drawing beneath it. Cells do not share
  variables: a notebook is a document, not a session.
- **Error hints** beside an interpreter's message, proposing a correction.
- **Ten tutorials**, one per language, under
  [docs/languages/tutorials](docs/languages/tutorials/).

### Help from inside the application

| Key or menu | What it does |
| --- | --- |
| `F1` | Context help: the manual section for the panel, language or control with focus |
| `Ctrl+F1` | Keyword inspector: the reference entry for the word under the cursor |
| Help > **Documentation** | The documentation browser, indexed from `docs/INDEX.md` |
| `F10` or `Ctrl+Shift+P` | The command palette, listing every action in the window by name |
| `F12` | The guided tour, a one-time walk through the window |

---

## Five-minute smoke test

Three programs demonstrate the shared language studio and debugger. For machine-specific exercises, use the manuals above.

1. **Turtle graphics.** Open `Examples/logo/mandala.logo` from **File > Open Example** and
   press **F9**. The canvas fills with a colour-cycled mandala -- nested loops, procedures
   and turtle geometry, in the Logo that was taught in 1967.
2. **Arrays and the right-to-left rule.** Open `Examples/apl/showcase.apl` and press
   **F9**. The output shows APL evaluating arrays without operator precedence: `2 3 ⍴ ⍳ 6`
   builds a 2-by-3 table, because `1 2 3` is one value there and not three.
3. **The debugger.** Click the gutter beside a line inside `TO CYCLECOLOR` in the mandala
   to set a breakpoint, then press **Debug** in the toolbar. The run stops before that
   line executes, the Debug panel lists the variables the procedure has, and the canvas
   holds the ink drawn so far. **Continue** resumes; the scrubber under the canvas steps
   the drawing back. A breakpoint in a BASIC program behaves the same way, because the
   panel is the same panel.

If something answered oddly, or a language printed something it should not have, the
[smoke report template](.github/ISSUE_TEMPLATE/tester-smoke-report.md) asks for exactly
the facts that make it fixable.

## Run from a checkout

```bash
./run.sh                                          # build if needed, then launch
./run.sh Examples/logo/mandala.logo               # open a program
./run.sh --run Examples/basic/hello.bas           # open and run it
./twc Examples/scheme/hello.scm -o hello-scheme   # a standalone executable
./api                                             # JSON-RPC on stdin/stdout
```

`run.sh` builds incrementally and passes its arguments to the IDE, including `--run`,
`--screenshot` and `--export`. `twc` is a terminal compiler that links the engines into a
single executable, and `api` is the automation service. To build by hand:
`cmake -S native -B native/build -DCMAKE_BUILD_TYPE=Release && cmake --build native/build -j`.

---

## Project evolution

Earlier versions were built on a different architecture: a Python application using
PySide6. The current application replaces that codebase with a C++20 and Qt 6 system,
reimplementing the language engines and making the boundaries between interpreters, the
interface, debugger and canvas explicit. The browser build is the same application carried
to another platform, not a separate port.

The 29.0.0 release marked a new start for the project. The move from MIT to AGPLv3
accompanied that architectural break and extends the source-sharing principle to modified
versions run as network services. The [project history](docs/project/history.md) records
what was replaced; the [architecture guide](docs/maintainer/architecture.md) explains the
system that stands now.

---

## Working on the project

| Read | For |
| --- | --- |
| [CONTRIBUTING.md](CONTRIBUTING.md) | Setup, the gates, and the recipe for adding a language, a command or a lesson |
| [docs/maintainer/testing.md](docs/maintainer/testing.md) | The suites, the example gate, the command matrix and the parity corpus |
| [docs/maintainer/architecture.md](docs/maintainer/architecture.md) | How the application is put together, and why |
| [.github/SUPPORT.md](.github/SUPPORT.md) | Where to ask, and what is supported |
| [SECURITY.md](SECURITY.md) | Reporting a vulnerability, privately |
| [CODE_OF_CONDUCT.md](CODE_OF_CONDUCT.md) | The standard expected here |
| [docs/project/history.md](docs/project/history.md) | What changed, release by release, and what the PySide6 port replaced |

### Not built yet

An automatic update check, Snap packaging, an arm64 AppImage, a fully static build, and
automatic publishing to a distribution repository. Each is recorded in
[docs/maintainer/roadmap.md](docs/maintainer/roadmap.md) and registered in
[`native/share/unbuilt.txt`](native/share/unbuilt.txt), so shipping one without
correcting these pages fails `make doc-claims`.

---

## About this repository

The description and topics below are the canonical text for this repository. GitHub's
**About** box is set in the repository settings rather than in a file, so this copy is the
one to keep in step with the project.

### Description

```text
A retro-computing universe: original HB-1 and HB-2 computer systems, CHIP-8,
ten classic language engines, a unified debugger and hands-on computing education.
```

### Topics

```text
retro-computing
computer-architecture
virtual-machine
chip8
emulator
computer-history
ide
interpreter
debugger
turtle-graphics
basic
logo
pilot
comal
rexx
scheme
focal
apl
smalltalk
forth
```

Releases carry `.deb`, `.rpm`, tarball and AppImage packages for Linux in x86_64 and
arm64, plus a `.flatpak` bundle. Building from source is how to work on the application
itself; [getting started](docs/user/getting-started.md) gives the procedure.
