# Release Readiness — Time Warp Studio 32.0.0

Historical transition record, not current release qualification. The published
32.0.1 release supersedes it; see the maintainer release guide and centerpiece
plan for ongoing work.

The state of the 32.0.0 transition for maintainer review. This file records what
was validated, what was not run on this host, and what remains the maintainer's
decision. It is not a release: nothing is published, no tag is created, and the
repository is not renamed.

## Identity

| Item | Value |
| --- | --- |
| Product name | Time Warp Studio |
| Version | 32.0.0 (`VERSION`) |
| Tagline | Ten classic languages. One modern workstation. |
| Settings scope | `TimeWarpUniverse` (kept as a compatibility identifier) |
| Data directory | `~/.time_warp` (unchanged) |
| Package name | `time-warp-universe` (kept) |
| Flatpak id | `org.honeybadger.TimeWarpUniverse` (kept) |
| Repository | not renamed |

The rebrand changed the display name everywhere a person sees it — window title,
About box, desktop entry, Flatpak display name, banner, README and documentation —
and kept every identifier an upgrade or an integration depends on. The full
account is in [the migration guide](docs/maintainer/migration.md).

## What was validated (this host)

| Check | Result |
| --- | --- |
| Build (Release, `-Werror`) | clean |
| CTest suites | 22 of 24 pass; `ui_layout_tests` and `media_tests` fail on pre-existing macOS-host assertions and pass in Linux CI |
| Example corpus (`smoke`) | all 67 programs ran |
| Command matrix | 535 rows behaved |
| REPL matrix | 535 rows behaved |
| Parity corpus (`golden`) | 432 agreed, 0 differed, 12 documented divergences |
| Documentation claims / links / lint | clean |
| Tree / registry / structure gates | clean |

The host is macOS; the project is Linux-only, so the two failing suites are
platform artifacts, not regressions.

## Not validated on this host

These need a Linux build host or a full release pipeline and are recorded rather
than claimed:

- Release **and** Debug configurations (Release built; Debug not run here)
- AddressSanitizer and UndefinedBehaviorSanitizer jobs
- x86_64 and ARM64 Linux builds
- `.deb`, `.rpm`, AppImage, Flatpak and tarball install checks
- The WebAssembly build
- Application startup, shutdown and offline behaviour on Linux
- An in-place upgrade from a 31.0.2 installation, proving the settings scope and
  data directory carry over unchanged

## Done, and not done

**Done in this change set:** the machine removal and the rebrand, the migration
audit under [`docs/migration/`](docs/migration/), the enhancement report, the
migration guide, the release note in the project history, and the security policy
version correction.

**Optional packaging material (task 16).** The Flathub manifest already exists as
`packaging/flatpak/org.honeybadger.TimeWarpUniverse.yml` and its metainfo. An AUR
`PKGBUILD` is not prepared yet: it must name a release tarball and tag, neither of
which exists until the maintainer approves the release, so a draft would be a
broken recipe. It is recorded here rather than claimed as shipped.

**Deliberately not done:** no release tag, no publication to any package
repository (including AUR and Flathub), no remote repository rename, and no
removal of historical releases or archival tags. The maintainer retains final
authority over publication.

## For the maintainer

Before publication, run the full Linux matrix in
[`docs/maintainer/release.md`](docs/maintainer/release.md). The licence
reconciliation is resolved: the tree is uniformly AGPL-3.0-only, recorded in
[`docs/migration/LICENSE_REVIEW.md`](docs/migration/LICENSE_REVIEW.md). The one
remaining decision is the repository rename to `Time_Warp_Studio`, which GitHub
performs with a history-preserving redirect and which must not be done until
approved.
