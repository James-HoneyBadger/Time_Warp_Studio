// SPDX-License-Identifier: AGPL-3.0-only

#include "timewarp/ui/app.hpp"

#include <QCoreApplication>
#include <QFile>
#include <QGuiApplication>
#include <QSettings>
#include <QStringList>

// Supplied by CMake from the repository's VERSION file. The fallback keeps a
// standalone compile of this file working.
#ifndef TIME_WARP_VERSION
#define TIME_WARP_VERSION "0.0.0"
#endif

namespace timewarp::ui {
namespace {

/// Copies one settings scope from the name the product shipped under before it
/// was renamed, once.
///
/// The keys are this application's own: the PySide6 build's `TimeWarp`/`IDE`
/// schema was never shared, so there is nothing to translate. The copy happens
/// only when this build has not written the new scope yet, which is what makes
/// it a migration rather than a merge that could overwrite a choice made since
/// the rename.
void migrateSettingsFrom(const QString& oldOrganization, const QString& oldApplication) {
    QSettings current;
#ifdef __EMSCRIPTEN__
    // `localStorage` has no file to test: the marker is the record that this
    // build has already been here, so a later visit cannot overwrite a choice.
    constexpr const char* kMarker = "identity/settingsMigratedFrom";
    if (current.contains(QString::fromLatin1(kMarker))) {
        return;
    }
#else
    // A file that exists is a scope this build has already written, and a file
    // that does not is a scope it has never used. Asking the file rather than
    // `allKeys()` matters on a host whose settings backend merges a system-wide
    // domain into every scope: there `allKeys()` is never empty.
    if (QFile::exists(current.fileName())) {
        return;
    }
#endif
    // The two-argument constructor is NativeFormat on every host. The current
    // scope came from the default-format constructor, and the browser changes
    // that default to `localStorage`, so the old scope is opened with the same
    // format rather than a different backend.
    QSettings previous{QSettings::defaultFormat(), QSettings::UserScope, oldOrganization,
                       oldApplication};
#ifndef __EMSCRIPTEN__
    if (!QFile::exists(previous.fileName())) {
        return;
    }
#endif
    const QStringList keys = previous.allKeys();
    for (const QString& key : keys) {
        current.setValue(key, previous.value(key));
    }
#ifdef __EMSCRIPTEN__
    current.setValue(QString::fromLatin1(kMarker), true);
#endif
}

}  // namespace

void applyApplicationIdentity() {
    QCoreApplication::setOrganizationName(QStringLiteral("TimeWarpUniverse"));
    QCoreApplication::setApplicationName(QStringLiteral("TimeWarpUniverse"));
    QCoreApplication::setApplicationVersion(version());

#ifdef __EMSCRIPTEN__
    // The browser's default is an INI file in the in-memory home directory, which a
    // reload throws away: the theme, the window layout and the list of open documents
    // would reset on every visit. `localStorage` is synchronous, so it needs neither
    // the IndexedDB volume nor a JSPI-enabled build, and the settings are small enough
    // for its five-megabyte allowance. Set here because a format chosen after the first
    // `QSettings` object exists is too late.
    QSettings::setDefaultFormat(QSettings::WebLocalStorageFormat);
#endif

    // The desktop entry this window belongs to. A distribution package names it
    // after the product, and a Flatpak names it after the application id; the
    // sandbox says which by exporting FLATPAK_ID, so the same binary is right in
    // both. Without it the window is not associated with its launcher and the
    // dock shows a second, unnamed icon.
    QString desktop = qEnvironmentVariable("FLATPAK_ID").trimmed();
    if (desktop.isEmpty()) {
        desktop = QStringLiteral("time-warp-universe");
    }
    QGuiApplication::setDesktopFileName(desktop);

    migrateSettingsFrom(QStringLiteral("TimeWarpStudio"), QStringLiteral("TimeWarpStudio"));
}

void applyApplicationIdentity(const QString& applicationName, const QString& desktopName) {
    QCoreApplication::setOrganizationName(QStringLiteral("TimeWarpUniverse"));
    QCoreApplication::setApplicationName(applicationName);
    QCoreApplication::setApplicationVersion(version());
    if (!desktopName.isEmpty()) {
        QGuiApplication::setDesktopFileName(desktopName);
    }
    // The machines keep the application name they shipped with; only the suite's
    // organisation changed, so their own settings move from the old suite scope.
    migrateSettingsFrom(QStringLiteral("TimeWarpStudio"), applicationName);
}

QString version() { return QString::fromUtf8(TIME_WARP_VERSION); }

}  // namespace timewarp::ui
