# Time Warp Studio

![Time Warp Studio](hb-classic-banner.svg)

A programming environment for ten classic languages: BASIC, Logo, PILOT, FOCAL, APL, Forth, Scheme, COMAL, REXX and Smalltalk. Includes a debugger, turtle graphics, lessons and executable generation.

Native C++20 and Qt 6 on Linux (x86-64 and ARM64), with a WebAssembly browser edition. Tested on Debian 13 running on an Intel Core 2 Duo.

[![Version](https://img.shields.io/badge/Version-33.0.0-orange)](https://github.com/HoneyBadgerUniverseLLC/Time_Warp_Studio)

[Try it in your browser](https://honeybadgeruniversellc.github.io/Time_Warp_Studio/) | [Linux downloads](https://github.com/HoneyBadgerUniverseLLC/Time_Warp_Studio/releases) | [Getting started](docs/user/getting-started.md)

[Lessons](docs/lessons/README.md) | [Language reference](docs/languages/reference.md) | [Documentation](docs/user/the-ide.md)

[AGPL v3](LICENSE)

## Install

| You have | Take | Then |
| --- | --- | --- |
| Ubuntu, Debian, Mint or Pop!_OS | `amd64 or arm64 .deb` | `sudo apt install ./DOWNLOADED_FILE.deb` |
| Fedora, RHEL or openSUSE | `x86_64 or aarch64 .rpm` | `sudo dnf install ./DOWNLOADED_FILE.rpm` |
| any other Linux, or arm64 | `Linux tarball for your architecture` | `Extract into a directory you control; follow the getting-started guide` |

AppImage and Flatpak are deferred to 33.0.1 for runtime testing.

Replace DOWNLOADED_FILE with the actual asset filename. Existing release assets and internal package identifiers retain their historical names for compatibility; see the [migration guide](docs/maintainer/migration.md).

`uname -m` reports the architecture, `x86_64` or `aarch64`.

[Getting started](docs/user/getting-started.md) covers the full procedure, the build
requirements and what to do when a build fails.

## Not built yet

Snap packaging and the automatic update check are not available. See the [roadmap](docs/maintainer/roadmap.md).

## Classic edition

[Time Warp Classic](editions/classic/README.md) is maintained here as an independently installable Python edition under its original [MIT license](editions/classic/LICENSE). Its source history and package identity are preserved separately from Studio.
