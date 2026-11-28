// SPDX-License-Identifier: AGPL-3.0-only
//
// Application identity: who this build is, as far as the operating system and
// QSettings are concerned.
//
// Keeping this in one place matters because the answer has to agree with itself:
// the window title, the settings file, the data directory and any future
// single-instance or desktop-file integration all derive from it.

#pragma once

#include <QString>

namespace timewarp::ui {

/// Applies the organisation name, application name and version to
/// `QCoreApplication`. Call once, before anything constructs a `QSettings`.
///
/// **The settings identity is deliberately *not* the removed PySide6 build's.**
/// That build used `TimeWarp` / `IDE`, so its file was
/// `~/.config/TimeWarp/IDE.conf`; this one is `~/.config/TimeWarpUniverse/TimeWarpUniverse.conf`.
///
/// The two schemas are unrelated — that build stored `geometry`, `windowState` and
/// dock state for its own widget tree, this build stores `layout/...` — so sharing
/// a scope would work today only because no key happens to collide. That is the
/// kind of coincidence that turns into silent corruption the moment somebody adds
/// a matching key, and unlike a build error it would surface as a window that
/// restores into a state the user cannot drag their way out of. Separate
/// identities make it structurally impossible.
///
/// Carrying a user's preferences across would be a *migration*, not a shared file:
/// read the old settings once, translate the theme name and recent files, write this
/// build's own keys. Nothing reads the PySide6 file, so an ex-user of that build
/// arrives with default settings and their own files.
///
/// **The product was renamed, and its own settings move with it.** Until the rename
/// this build used `TimeWarpStudio`/`TimeWarpStudio`; the first call after the rename
/// copies that scope's keys into `TimeWarpUniverse`/`TimeWarpUniverse` when this
/// build has not written the new scope yet. That is a copy of this build's own schema,
/// not a translation of the unrelated PySide6 one, and it runs once: a scope the user
/// has already used is never overwritten.
///
/// **User *content* is a different question, and the answer is the opposite.**
/// That build kept projects, lesson progress and exports under `~/.time_warp`, and
/// this build uses the same directory. Content belongs to the user rather than to
/// an implementation: a program written in one build opens in the other. Only
/// settings are private.
void applyApplicationIdentity();

/// Applies the identity for one of the project's other applications.
///
/// The machines are processes of their own, so each needs its own settings scope:
/// one file shared between the application and three machines would have their window
/// layouts and ROM folders overwriting each other. The organisation is the suite,
/// the application name is the program, and *desktopName* is the desktop entry the
/// window belongs to, so the dock matches the launcher.
///
/// The machines keep the application name they shipped with, so only the
/// organisation changes; their settings are copied from the former
/// `TimeWarpStudio` suite scope the same way the application's are.
void applyApplicationIdentity(const QString& applicationName, const QString& desktopName);

/// The project version, from the repository's `VERSION` file via CMake, so the
/// window title and the packaged version cannot drift apart.
[[nodiscard]] QString version();

}  // namespace timewarp::ui
