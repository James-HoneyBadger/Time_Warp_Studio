# Time Warp Studio

*Honey Badger Universe LLC*

![Time Warp Studio — Ten classic languages, one modern workstation; Honey Badger Universe LLC](hb-classic-banner.svg)

**A native, offline programming and educational workstation for ten classic programming languages, with integrated debugging, interactive graphics, executable generation and hands-on computing education.**

Time Warp Studio is a classic-language development and educational workstation.
Ten historical languages run as native libraries inside one C++20 / Qt 6
environment, each keeping its own execution model while sharing an editor, a
debugger, a turtle-graphics canvas, project tools and a SQL database. Write a
program, step through it, watch it draw, and turn it into a standalone
executable.

[![Languages](https://img.shields.io/badge/languages-10-blue)](#the-ten-languages)
[![Platform](https://img.shields.io/badge/platform-Linux-green)](docs/user/getting-started.md)
[![License: AGPL v3](https://img.shields.io/badge/License-AGPL_v3-blue.svg)](LICENSE)
[![Version](https://img.shields.io/badge/Version-32.0.2-orange)](https://github.com/James-HoneyBadger/TimeWarpStudio)

**[Try in your browser](https://james-honeybadger.github.io/TimeWarpStudio/)** ·
**[Download for Linux](https://github.com/James-HoneyBadger/TimeWarpStudio/releases/latest)** ·
**[Start learning](docs/lessons/README.md)**

No account required. The native application works offline. The browser
edition is hosted on GitHub Pages; its first load needs a connection.

Time Warp Studio is the Honey Badger Universe workshop's centerpiece for
programming and computing education. See the
[centerpiece polish plan](docs/maintainer/centerpiece-plan.md) for the
current development priorities.

## Two editions

| Edition | Implementation | License |
| --- | --- | --- |
| Time Warp Studio | Native C++20 / Qt 6 workstation, ten classic languages | AGPL-3.0 |
| [Time Warp Classic](editions/classic/README.md) | Independent Python / Tkinter environment, nine languages | MIT |

Classic is maintained in this repository under `editions/classic/`. Its original
history, interpreter, package name (`timewarp-classic`), command (`timewarp`)
and license remain intact. Studio and Classic are separately installable; neither
requires the other. The repository's root license applies to Studio, and
[Classic's MIT license](editions/classic/LICENSE) applies to Classic.

## What is here

| Surface | What you can do |
| --- | --- |
| [Language studio](docs/user/the-ide.md) | Ten native interpreters, a shared programming environment, debugger, turtle graphics and project tools. |
| [Learning laboratory](docs/lessons/README.md) | Executable lessons, examples, notebooks and language tutorials for learning by experimentation. |
| [Automation](docs/user/automation.md) | A local JSON-RPC API, command-line tools and standalone executable generation. |

The CHIP-8, HB-1 and HB-2 computer systems have moved to their own projects: the
[Kestrel family](https://github.com/James-HoneyBadger/HB_Kestrel) and the
[COSMAC VIP](https://github.com/James-HoneyBadger/CHIP8). Their original
implementations are preserved in the [migration archive](https://github.com/James-HoneyBadger/TimeWarpStudio/tree/archive/time-warp-universe). The transfer is recorded in the [migration report](docs/migration/VERIFICATION_REPORT.md).

## Choose an expedition

| If you want to… | Start here |
| --- | --- |
| Compare programming paradigms | Try the ten language tutorials and run equivalent programs. |
| Teach programming or computing history | Use the curriculum, examples, notebooks and debugger. |
| Embed or automate a language engine | Explore the C++ libraries, compiler and JSON-RPC API. |
| Run a simulated computer | Use the [Kestrel family](https://github.com/James-HoneyBadger/HB_Kestrel) or the [COSMAC VIP](https://github.com/James-HoneyBadger/CHIP8) — separate projects. |

## Quick start (no compile)

The current [Linux release](https://github.com/James-HoneyBadger/TimeWarpStudio/releases/latest)
carries a built application for Linux with the Qt runtime inside it: no compiler, no
package manager, and no Qt to fetch. The AppImage is the shortest path. Download the x86_64 AppImage and substitute
its exact filename for DOWNLOADED_FILE.AppImage below.

```bash
chmod +x "./DOWNLOADED_FILE.AppImage"
"./DOWNLOADED_FILE.AppImage"
```

The `.deb`, `.rpm`, Flatpak bundle and tarball that ship in the same release are in the
[install table](#install) below. The project is Linux only -- there is no Windows or macOS
build and no installer for either -- and it also builds for the browser, the same
application compiled to WebAssembly, which [the WebAssembly
guide](docs/maintainer/wasm.md) describes.

## Install

| You have | Take | Then |
| --- | --- | --- |
| a Linux desktop, nothing to install | `x86_64 AppImage` | Make it executable and run it. No root access, no package manager, no Qt to fetch. |
| any distribution, sandboxed with its own Qt | `x86_64 Flatpak bundle` | `flatpak install ./DOWNLOADED_FILE.flatpak`, then run **Time Warp Studio** from the menu. |
| Ubuntu, Debian, Mint or Pop!_OS | `amd64 or arm64 .deb` | `sudo apt install ./DOWNLOADED_FILE.deb` |
| Fedora, RHEL or openSUSE | `x86_64 or aarch64 .rpm` | `sudo dnf install ./DOWNLOADED_FILE.rpm` |
| any other Linux, or arm64 | `Linux tarball for your architecture` | `Extract into a directory you control; follow the getting-started guide` |

Replace DOWNLOADED_FILE with the actual asset filename. Existing release assets and internal package identifiers retain their historical names for compatibility; see the [migration guide](docs/maintainer/migration.md).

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

- **68 example programs** across the ten languages, each run by a gate. **File > Examples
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

Three programs demonstrate the shared language studio and debugger.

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
A native, offline programming and educational workstation for ten classic
programming languages, with integrated debugging, interactive graphics,
executable generation and hands-on computing education.
```

### Topics

```text
ide
interpreter
debugger
turtle-graphics
programming-language
computer-history
education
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

Part of the [Honey Badger Universe workshop](https://github.com/James-HoneyBadger/James-HoneyBadger#philosophy--open-source-commitment). Built for curiosity; shared for anyone interested.
