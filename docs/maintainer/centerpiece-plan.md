# Time Warp Studio — the centerpiece

## Direction

Time Warp Studio is the workshop's programming and learning environment.
It should be immediately understandable to someone who has never heard of
Honey Badger Universe, while rewarding someone who has spent decades
programming. Ten languages, one coherent environment, no account or
mandatory network services. Keep the emulated computers in their own
repositories. Make the existing studio excellent before adding a language.

## Evidence from the December 5, 2026 review

- Main: 47ae17f. Current VERSION and published release: 32.0.1.
- Native C++ and WebAssembly workflows succeeded at e00f450; the v32.0.1
  release workflow succeeded. The latest main documentation, version and
  security checks passed. These are different revisions; do not merge
  their results into a claim of a freshly qualified build.
- GitHub's rolling 14-day traffic at review: 747 clones, 222 unique
  cloners; 168 views, 42 unique visitors. Clones are not active users.
  There were 25 stars and one fork. Treat these as context, not goals.
- The release contains eight application assets and matching SHA-256 files.
  Linux is the supported native target; the browser is a separate target.
  Existing package names and settings identifiers intentionally retain
  TimeWarpUniverse for compatibility.
- The README hides the browser route below lengthy introductory text and
  contains no actual studio screenshot. CI's native layout artifact shows
  an empty project pane using roughly one-third of the width at 1400x900.
  The useful editor, output and graphics areas deserve more space.
- Several issue templates, support links and package metadata refer to
  Time_Warp_Studio instead of the actual canonical TimeWarpStudio name.
- RELEASE_READINESS.md is a historical 32.0.0 transition record; the
  maintainer roadmap still describes 30.x and three extracted machines.
- Native source is already sensibly divided: about 26,737 lines of UI
  source, 25,405 of language implementation and 15,566 of headers.
  Preserve the C++20/Qt 6 separation and existing regression gates.

## P0 — clarity and trust

- Put Try in your browser, Download for Linux and Start learning at the
  top of the README. Keep release and platform limitations explicit.
  Verify the deployed browser build, not just its workflow.
- Canonicalize current repository and Pages URLs in support, templates,
  build metadata and installation instructions. Keep historical records
  and package, settings and data identifiers intact.
- Distinguish current release evidence from historical readiness reports.
  Generate supported-platform and example counts from their sources where
  practical. Verify every current link, package name and version.
- Show real screenshots of a running Logo drawing, BASIC output and a
  paused debugger. Use actual CI renders from a named revision; no
  mockups masquerading as product screenshots.

Exit: a new visitor can identify the product, run it and find its manual
without knowing anything about its predecessor or internal architecture.

## P1 — first five minutes and everyday usability

- Welcome screen or compact start panel: new program, open an example,
  continue a project, start a lesson and read the manual. Avoid blocking
  the user with a tour or making an account necessary.
- Default dock widths and splitters should prioritize editor and output.
  Keep project tree compact when empty; let the canvas expand when used.
  Preserve saved layouts and provide explicit reset. Test small windows,
  keyboard navigation, scaling and high contrast.
- Streamline the first example: open, run, see the result, edit one
  line, rerun, save and reopen. Cover errors, input, stop, recovery and
  explicit project creation.
- Refine the existing Contemporary Classic theme and affordances, not
  a new UI framework. Use readable contrast, clear status indicators and
  discoverable actions. Keep retro themes available.
- Add a small curated examples gallery with actual output and links to
  lessons; the full example corpus remains available.

Exit: first launch, run/stop, input, save/reopen and layout tests pass
at 1024x768 and 1400x900 and on supported browser sizes. Review real
screenshots and keyboard-only workflows; no regression in saved data.

## P2 — make the ten languages shine

- Audit each interpreter against its own documented dialect and command
  matrix. Distinguish historical semantics from intentional extensions.
  Do not claim exact compatibility with historical machines.
- Add equivalent examples across languages: arrays, recursion, objects,
  stack operations, turtle geometry, text processing and educational
  exercises. Show what makes each language different, not ten identical
  hello-world programs.
- Verify debugger, REPL, breakpoints, step/stop and error messages with
  interactive fixtures, including invalid input and runtime limits.
- Verify compilation and standalone player output where supported.
  Test notebook and project round trips, SQL persistence and exports.
- Review the curriculum for useful progression and offline accessibility;
  all worked solutions pass and starters fail their intended checkpoints.

Exit: every example, command, REPL row, frozen corpus and lesson gate
passes. Language-specific limitations remain documented.

## P3 — engineering and distribution

- Keep UI/engine contracts and the central language registry. Refactor
  only measured pain points; do not replace the working interpreter stack.
- Review ownership across runner threads, cancellation, bounded queues,
  file path confinement, SQLite, notebook parsing and explicit terminal
  access. The interpreter is not a security sandbox for hostile code.
- Linux Release/Debug, ASan/UBSan, x86_64/aarch64 packages and browser
  tests must pass at the release commit. Exercise install, launch,
  offline use, upgrade from 31.0.2 and removal without data loss.
- Verify every package's actual contents and SHA-256. Validate AppStream,
  desktop entry and Flatpak manifest; add accurate screenshots. Prepare
  AUR/Flathub submissions only after qualification and maintainer approval.
- Add a separate, non-publishing release rehearsal. The existing manual
  release workflow publishes artifacts; do not use it as a dry run.
- Evaluate macOS native support separately from Linux support. A successful
  local compile is not a supported platform. Defer Windows until justified.

Exit: installation and upgrade evidence for each advertised package;
native and browser artifacts have reproducible version and provenance.

## P4 — a small connected workshop

Offer optional export/import of trusted programs and examples through
HB Link, with explicit destination and preserved source format. No
automatic execution, cloud AI, telemetry or dependency on the hub.
Use documented native SDKs for the other OSs only where the languages
and formats really fit; do not promise binary compatibility.

Exit: a source example can be transferred and independently opened,
with unsupported targets refused clearly. Studio remains fully useful
on its own.

## Release discipline

One focused change and its tests per commit. Prioritize defect fixes and
user journeys over feature counts. Report evidence by exact revision,
platform, and scope. No new tag or publication without approval. The
workshop philosophy is the constraint, not a marketing campaign.
