// SPDX-License-Identifier: AGPL-3.0-only

#include "main_window_internal.hpp"

#include "timewarp/ui/icons.hpp"
#include "timewarp/ui/main_window.hpp"

#include "timewarp/lang/executor.hpp"
#include "timewarp/lang/watch.hpp"
#include "timewarp/ui/chip8_text.hpp"
#include "timewarp/ui/native_runner.hpp"
#include "timewarp/ui/wasm_storage.hpp"

#include <QAction>
#include <QApplication>
#include <QClipboard>
#include <QCloseEvent>
#include <QComboBox>
#include <QDateTime>
#include <QDockWidget>
#include <QDesktopServices>
#include <QDir>
#include <QFile>
#include <QFileDialog>
#include <QFileInfo>
#include <QLabel>
#include <QMenu>
#include <QMessageBox>
#include <QPlainTextEdit>
#include <QPointer>
#ifdef TIME_WARP_HAVE_PRINT
#endif
#include <QSaveFile>
#include <QSettings>
#include <QSignalBlocker>
#include <QSplitter>
#include <QStatusBar>
#include <QTabWidget>
#include <QTextDocument>
#include <QUrl>

#include <memory>
#include <string>
#include <vector>

#include "timewarp/canvas/host_adapter.hpp"
#include "timewarp/canvas/qt_bridge.hpp"
#include "timewarp/ui/app.hpp"
#include "timewarp/ui/app_paths.hpp"
#include "timewarp/ui/benchmark.hpp"
#include "timewarp/ui/breakpoints.hpp"
#include "timewarp/ui/code_editor.hpp"
#include "timewarp/ui/classroom_marker.hpp"
#include "timewarp/ui/command_palette.hpp"
#include "timewarp/ui/export.hpp"
#include "timewarp/ui/find_bar.hpp"
#include "timewarp/ui/find_in_files.hpp"
#include "timewarp/ui/gallery.hpp"
#include "timewarp/ui/notebook_window.hpp"
#include "timewarp/ui/formatter.hpp"
#include "timewarp/ui/help_browser.hpp"
#include "timewarp/ui/panels.hpp"
#include "timewarp/ui/preferences.hpp"
#include "timewarp/ui/profile_report.hpp"
#include "timewarp/ui/project_panel.hpp"
#include "timewarp/ui/repl_runner.hpp"
#include "timewarp/ui/sql_panel.hpp"
#include "timewarp/sql/database.hpp"
#include "timewarp/ui/resizable_tab_widget.hpp"
#include "timewarp/ui/scrubber.hpp"
#include "timewarp/ui/snippet_dialog.hpp"
#include "timewarp/ui/snippets.hpp"
#include "timewarp/ui/sound_player.hpp"
#include "timewarp/ui/tour.hpp"
#include "timewarp/ui/syntax_highlighter.hpp"
#include "timewarp/ui/terminal_widget.hpp"
#include "timewarp/ui/themes.hpp"
#include "timewarp/ui/turtle_canvas.hpp"
#include "timewarp/ui/version_history.hpp"
#include "timewarp/ui/ui_style.hpp"

// Supplied by CMake from the repository's VERSION file, so the window title and
// the packaged version cannot drift apart. The fallback keeps a standalone
// compile of this file working.
#ifndef TIME_WARP_VERSION
#define TIME_WARP_VERSION "0.0.0"
#endif

namespace timewarp::ui {

// The settings keys and the small helpers the sections share; they were an
// anonymous namespace in the one-file version, and a `using` is what keeps the call
// sites reading the same.
using namespace detail;

// ---------------------------------------------------------------------------
// Persistence
// ---------------------------------------------------------------------------

void MainWindow::saveLayout() const {
    QSettings settings;
    settings.setValue(kSettingGeometry, saveGeometry());
    // Docks and toolbars have no useful geometry to save without an
    // `objectName` on each of them, which is why naming the widgets is a
    // precondition for this working at all.
    settings.setValue(kSettingWindowState, saveState());

    // Qt saves dock and toolbar arrangement but knows nothing about splitters, so
    // the editor/output divider survives a restart only because of this block.
    settings.beginWriteArray(kSettingSplitters, 4);
    const QSplitter* const splitters[] = {main_splitter_, editor_column_splitter_,
                                          editor_pane_splitter_,
                                          output_canvas_splitter_};
    for (int index = 0; index < 4; ++index) {
        settings.setArrayIndex(index);
        // The index is positional. Reordering the array above without bumping
        // the count or the product version silently restores the wrong geometry,
        // so the worst case is only ever a reset to defaults.
        settings.setValue(QStringLiteral("state"), splitters[index]->saveState());
    }
    settings.endArray();
}

void MainWindow::restoreLayout() {
    QSettings settings;
    if (const QVariant geometry = settings.value(kSettingGeometry);
        geometry.isValid()) {
        restoreGeometry(geometry.toByteArray());
    }
    if (const QVariant state = settings.value(kSettingWindowState);
        state.isValid()) {
        restoreState(state.toByteArray());
    }
    // The strip is not one of the docks a saved state can have hidden: it is a
    // fixed part of the window, and a state written before it existed must not
    // leave a session without it.
    if (function_key_dock_ != nullptr) {
        function_key_dock_->setVisible(true);
    }

    QSplitter* const splitters[] = {main_splitter_, editor_column_splitter_,
                                    editor_pane_splitter_, output_canvas_splitter_};
    const int stored = settings.beginReadArray(kSettingSplitters);
    for (int index = 0; index < 4; ++index) {
        settings.setArrayIndex(index);
        const QByteArray state =
            settings.value(QStringLiteral("state")).toByteArray();
        // Only restore what was actually written. A settings file from an older
        // build, or a truncated one, then leaves that splitter at its default
        // instead of producing a window with a zero-width pane and no way back.
        if (index < stored && !state.isEmpty()) {
            splitters[index]->restoreState(state);
        }
    }
    settings.endArray();
}

void MainWindow::closeEvent(QCloseEvent* event) {
    // Anything running is stopped first. `~QThread` joins and the worker holds a
    // child process, so closing the window during a runaway program would
    // otherwise appear to hang -- and the stop flag is checked per form, so the
    // join is bounded by one form rather than by the program.
    stopEngines();

    // Every open document gets its say before the window goes, and any Cancel
    // aborts the whole close -- in both panes. A prompt that asked only the
    // left-hand tab list discarded an edited document in the split without a word,
    // which is the loss the rest of this function exists to prevent.
    for (CodeEditor* editor : allEditors()) {
        if (!maybeSave(editor)) {
            event->ignore();
            return;
        }
    }
    // A child process is not a QThread: without this the shell outlives the
    // window that started it. After the save prompts, so cancelling a close
    // leaves a running shell running.
    if (terminal_widget_ != nullptr) {
        terminal_widget_->stop();
    }
    saveLayout();
    saveSession();
    event->accept();
}

void MainWindow::saveSession() const {
    // Only documents with a path: an untitled buffer has no name to reopen, and a
    // tab restored as "untitled 3" would be a document the user never had.
    QSettings settings;
    settings.setValue(kSettingOpenFiles, openFilePaths());
    settings.setValue(kSettingSecondaryFiles, secondaryFilePaths());
    settings.setValue(kSettingEditorSplit, editor_split_);
}

int MainWindow::restoreSession() {
    QSettings settings;
    const QStringList files = settings.value(kSettingOpenFiles).toStringList();
    int reopened = 0;
    for (const QString& path : files) {
        // Silently: a file that has been moved or deleted since the last session
        // is a missing file, not an error the user has to dismiss at startup --
        // which is also what makes this safe to call before `show()`.
        if (openFile(path, OpenFailure::Silent)) {
            ++reopened;
        }
    }

    // The other pane's documents, moved across after opening. Opening into the
    // primary and moving is deliberate: `openFile` is the one path that knows how
    // to load a document, and teaching it a target pane would give it a second
    // reason to change.
    const QStringList secondary = settings.value(kSettingSecondaryFiles).toStringList();
    editor_split_ = settings.value(kSettingEditorSplit, false).toBool();
    for (const QString& path : secondary) {
        if (!openFile(path, OpenFailure::Silent)) {
            continue;
        }
        if (CodeEditor* editor = currentEditor(); editor != nullptr) {
            moveEditorToPane(editor, editor_tabs_secondary_);
        }
        ++reopened;
    }
    // A saved split with nothing on the right is a blank pane, which reads as a
    // broken window. Show it only when there is a document in it.
    if (editor_split_ && editor_tabs_secondary_ != nullptr &&
        editor_tabs_secondary_->count() > 0) {
        editor_tabs_secondary_->show();
    } else {
        editor_split_ = false;
        if (editor_tabs_secondary_ != nullptr) {
            editor_tabs_secondary_->hide();
        }
    }
    // The project and the database are session state: the files and tables a
    // learner was working with come back with their documents.
    restoreProject();
    restoreSqlDatabase();
    return reopened;
}

QStringList MainWindow::recentFiles() const {
    return QSettings{}.value(kSettingRecentFiles).toStringList();
}

void MainWindow::noteRecentFile(const QString& path) {
    if (path.isEmpty()) {
        return;
    }
    // Absolute, so the same file reached by two different relative paths is one
    // entry rather than two.
    const QString absolute = QFileInfo{path}.absoluteFilePath();
    QStringList recent = recentFiles();
    recent.removeAll(absolute);
    recent.prepend(absolute);
    while (recent.size() > kRecentFileLimit) {
        recent.removeLast();
    }
    QSettings{}.setValue(kSettingRecentFiles, recent);
}

QStringList MainWindow::runHistory() const {
    return QSettings{}.value(kSettingRunHistory).toStringList();
}

void MainWindow::noteRun(const QString& source) {
    // One line per run: the path to reopen, the language to explain it, when it
    // ran, and enough of the first line to recognise it. The source itself is not
    // stored -- a settings file is not a document store, and a learner's settings
    // growing by a program per Run is not something to discover later.
    QString title;
    if (source.contains(QChar{0})) {
        // A binary ROM has no lines to quote, and half an opcode in the history
        // list is not a title.
        title = tr("binary ROM");
    } else {
        for (const QString& line : source.split(QLatin1Char('\n'))) {
            const QString trimmed = line.trimmed();
            if (!trimmed.isEmpty()) {
                title = trimmed.left(48);
                break;
            }
        }
    }
    if (title.isEmpty()) {
        return;  // an empty program is not a run worth remembering
    }
    const CodeEditor* editor = currentEditor();
    const QString path = editor != nullptr ? pathOf(editor) : QString{};
    const QString entry =
        QStringList{path.isEmpty() ? QStringLiteral("-") : path,
                    editor != nullptr ? settingsKey(languageOf(editor))
                                      : QStringLiteral("basic"),
                    QString::number(QDateTime::currentSecsSinceEpoch()),
                    (running_selection_ ? tr("selection: ") : QString{}) + title}
            .join(QLatin1Char('\t'));

    QStringList history = runHistory();
    history.removeAll(entry);
    history.prepend(entry);
    while (history.size() > kRunHistoryLimit) {
        history.removeLast();
    }
    QSettings{}.setValue(kSettingRunHistory, history);
    // The arrow on the Run button is easy to miss and there is no other place
    // that says the list exists. Once per installation is enough.
    if (tour_ != nullptr) {
        tour_->hint(QStringLiteral("run-history"));
    }
}

void MainWindow::rebuildRunMenu() {
    if (run_menu_ == nullptr) {
        return;
    }
    // Keep the three entries that are not history: Run, Stop, and the separator
    // that follows them. Rebuilding the whole menu would mean rebuilding those
    // too, and their shortcuts are already claimed.
    while (run_menu_->actions().size() > 2) {
        QAction* extra = run_menu_->actions().last();
        run_menu_->removeAction(extra);
        extra->deleteLater();
    }
    const QStringList history = runHistory();
    run_menu_->addSeparator();
    if (history.isEmpty()) {
        QAction* none = run_menu_->addAction(tr("(no runs yet)"));
        none->setEnabled(false);
        return;
    }
    for (const QString& entry : history) {
        const QStringList parts = entry.split(QLatin1Char('\t'));
        if (parts.size() < 4) {
            continue;
        }
        const QString path = parts.at(0);
        const QString title = parts.at(3);
        QAction* action = run_menu_->addAction(title);
        if (path != QLatin1String("-") && !QFileInfo{path}.exists()) {
            // Kept, but not runnable: the file moved. Saying so is better than
            // offering a click that opens a dialog about a missing file.
            action->setEnabled(false);
            action->setToolTip(tr("%1 is no longer there").arg(path));
            continue;
        }
        connect(action, &QAction::triggered, this, [this, path] {
            if (path != QLatin1String("-") && openFile(path)) {
                runCurrentDocument();
            }
        });
    }
}

void MainWindow::rebuildRecentMenu() {
    if (recent_menu_ == nullptr) {
        return;
    }
    recent_menu_->clear();
    const QStringList recent = recentFiles();
    if (recent.isEmpty()) {
        QAction* none = recent_menu_->addAction(tr("(nothing yet)"));
        none->setEnabled(false);
        return;
    }
    for (const QString& path : recent) {
        recent_menu_->addAction(QDir::toNativeSeparators(path), this,
                                [this, path] { openFile(path); });
    }
    recent_menu_->addSeparator();
    recent_menu_->addAction(tr("Clear Menu"), this, [this] { clearRecentFiles(); });
}

void MainWindow::clearRecentFiles() {
    // The session's document list is *not* touched: clearing the menu of paths a
    // user has visited is not the same as saying they were never working on what
    // is open now.
    QSettings{}.remove(kSettingRecentFiles);
}

namespace {

/// The examples resolver used to live here. It is in `app_paths.cpp` now, so that
/// File > Open Example and every other reader of `Examples/` find it one way.

}  // namespace

void MainWindow::newNotebook() {
    auto* notebook = new NotebookWindow{};
    notebook->setAttribute(Qt::WA_DeleteOnClose);
    notebook->show();
    notebook->raise();
}

void MainWindow::openNotebook() {
    const QString path = QFileDialog::getOpenFileName(
        this, tr("Open notebook"), QString{},
        tr("Time Warp notebook (*.%1)").arg(QLatin1String{kNotebookExtension}));
    if (path.isEmpty()) {
        return;
    }
    auto* notebook = new NotebookWindow{};
    notebook->setAttribute(Qt::WA_DeleteOnClose);
    QString error;
    if (!notebook->openPath(path, &error)) {
        QMessageBox::warning(this, tr("Could not open"), error);
        delete notebook;
        return;
    }
    notebook->show();
    notebook->raise();
}

void MainWindow::showExamplesGallery() {
    GalleryDialog gallery{this};
    connect(&gallery, &GalleryDialog::programChosen, this,
            [this](const QString& path) { openFile(path); });
    gallery.exec();
}

void MainWindow::rebuildExamplesMenu() {
    if (examples_menu_ == nullptr) {
        return;
    }
    examples_menu_->clear();
    const QDir root{examplesDir()};
    if (root.path().isEmpty() || !root.exists()) {
        // Not an error: a build made without the checkout has nothing to list,
        // and an empty menu with no explanation is the thing a user cannot
        // interpret.
        QAction* none = examples_menu_->addAction(tr("(no examples installed)"));
        none->setEnabled(false);
        return;
    }
    const QStringList folders =
        root.entryList(QDir::Dirs | QDir::NoDotAndDotDot, QDir::Name);
    int listed = 0;
    for (const QString& folder : folders) {
        const QDir directory{root.filePath(folder)};
        const QStringList files = directory.entryList(QDir::Files, QDir::Name);
        if (files.isEmpty()) {
            continue;
        }
        // The folder name is the settings key ("logo"), so the display name
        // ("Logo") comes from the same table the rest of the UI uses rather than
        // from the directory.
        const Language language = languageFromKey(folder);
        QMenu* submenu = examples_menu_->addMenu(
            language == Language::Unknown ? folder : displayName(language));
        submenu->setObjectName(QStringLiteral("examplesMenu.") + folder);
        for (const QString& file : files) {
            const QString path = directory.filePath(file);
            submenu->addAction(file, this, [this, path] { openExample(path); });
            ++listed;
        }
    }
    if (listed == 0) {
        QAction* none = examples_menu_->addAction(tr("(no examples installed)"));
        none->setEnabled(false);
    }
}

void MainWindow::openExample(const QString& path) {
    // Through openFile, so an example behaves like any other document: it lands
    // in the recent list, its language comes from the extension, and a second
    // click raises the tab it already has.
    openFile(path);
}

void MainWindow::setExecutionState(const QString& state, const QString& message) {
    execution_badge_->setText(state);
    statusBar()->showMessage(message, kStatusMessageMilliseconds);
}

// ---------------------------------------------------------------------------
// Documents
// ---------------------------------------------------------------------------

QString MainWindow::pathOf(const CodeEditor* editor) {
    return editor == nullptr ? QString{} : editor->property(kFilePathProperty).toString();
}

QString MainWindow::nameOf(const CodeEditor* editor) {
    if (editor == nullptr) {
        return {};
    }
    const QString path = pathOf(editor);
    if (!path.isEmpty()) {
        return QFileInfo{path}.fileName();
    }
    return editor->property(kUntitledLabelProperty).toString();
}

Language MainWindow::languageOf(const CodeEditor* editor) {
    if (editor == nullptr) {
        return defaultLanguage();
    }
    const QVariant chosen = editor->property(kLanguageOverrideProperty);
    if (chosen.isValid()) {
        const Language explicitChoice = languageFromKey(chosen.toString());
        if (explicitChoice != Language::Unknown) {
            return explicitChoice;
        }
    }
    const Language fromPath = languageForFile(pathOf(editor));
    // An unknown extension is BASIC, which is what the Python registry's
    // `language_name_for_extension` falls back to. Doing it here rather than in
    // `languageForFile` keeps "this file's extension means nothing to me" and
    // "this document runs BASIC" as separate facts.
    return fromPath == Language::Unknown ? defaultLanguage() : fromPath;
}

bool MainWindow::isChip8Document(const CodeEditor* editor) {
    return editor != nullptr && isChip8RomFile(pathOf(editor));
}

QTabWidget* MainWindow::activeEditorTabs() const {
    // Focus, not a stored "active pane": the user's idea of the current document
    // is the one their cursor is in, and clicking a tab moves focus with it.
    if (editor_tabs_secondary_ != nullptr && editor_tabs_secondary_->isVisible()) {
        if (QWidget* focus = QApplication::focusWidget(); focus != nullptr &&
                                                          editor_tabs_secondary_->isAncestorOf(focus)) {
            return editor_tabs_secondary_;
        }
    }
    return editor_tabs_;
}

QTabWidget* MainWindow::paneOf(CodeEditor* editor) const {
    if (editor == nullptr) {
        return nullptr;
    }
    if (editor_tabs_ != nullptr && editor_tabs_->indexOf(editor) >= 0) {
        return editor_tabs_;
    }
    if (editor_tabs_secondary_ != nullptr && editor_tabs_secondary_->indexOf(editor) >= 0) {
        return editor_tabs_secondary_;
    }
    return nullptr;
}

QList<CodeEditor*> MainWindow::allEditors() const {
    QList<CodeEditor*> editors;
    for (QTabWidget* pane : {editor_tabs_, editor_tabs_secondary_}) {
        if (pane == nullptr) {
            continue;
        }
        for (int index = 0; index < pane->count(); ++index) {
            if (auto* editor = qobject_cast<CodeEditor*>(pane->widget(index))) {
                editors.append(editor);
            }
        }
    }
    return editors;
}

QString MainWindow::duplicateLabelFor(const CodeEditor* source) const {
    const QString path = pathOf(source);
    if (path.isEmpty()) {
        return tr("%1 copy").arg(nameOf(source));
    }
    const QFileInfo info{path};
    const QString suffix = info.suffix();
    // `hello.bas` copies to `hello copy.bas` rather than `hello.bas copy`, so the
    // name Save As offers is the name the tab is already showing.
    return suffix.isEmpty() ? tr("%1 copy").arg(info.completeBaseName())
                            : tr("%1 copy.%2").arg(info.completeBaseName(), suffix);
}

CodeEditor* MainWindow::duplicateTab(QTabWidget* pane, int index) {
    if (pane == nullptr || index < 0 || index >= pane->count()) {
        return nullptr;
    }
    auto* source = qobject_cast<CodeEditor*>(pane->widget(index));
    if (source == nullptr) {
        return nullptr;
    }

    CodeEditor* copy = newFile();
    copy->setPlainText(source->toPlainText());
    // The language travels as an override rather than being guessed from a name:
    // the copy has no path of its own, and a copy of a Logo program is still a
    // Logo program even if it is called `untitled 7`.
    copy->setProperty(kLanguageOverrideProperty, settingsKey(languageOf(source)));
    copy->setProperty(kUntitledLabelProperty, duplicateLabelFor(source));
    copy->setBreakpoints(source->breakpoints());
    // Unsaved work, and it says so: closing it asks, and autosave keeps a copy.
    // `setPlainText` clears the flag, so this is set afterwards rather than before.
    copy->document()->setModified(true);
    updateTabLabel(copy);

    if (pane == editor_tabs_secondary_) {
        moveEditorToPane(copy, pane);
        refreshDocumentState();
    }
    setExecutionState(tr("ready"), tr("Duplicated %1").arg(nameOf(source)));
    return copy;
}

void MainWindow::addDocumentActions(QTabWidget* pane, int index, QMenu* menu) {
    if (pane == nullptr || menu == nullptr || index < 0 || index >= pane->count()) {
        return;
    }
    auto* editor = qobject_cast<CodeEditor*>(pane->widget(index));
    const QString path = pathOf(editor);
    if (path.isEmpty()) {
        // An untitled buffer has no path to copy and no folder to open, so the two
        // entries would be offers to do nothing.
        return;
    }
    menu->addSeparator();
    menu->addAction(tr("Copy File Path"), this, [path] {
        QGuiApplication::clipboard()->setText(QDir::toNativeSeparators(path));
    });
    menu->addAction(tr("Open Containing Folder"), this, [this, path] {
        const QString folder = QFileInfo{path}.absolutePath();
        if (!QDesktopServices::openUrl(QUrl::fromLocalFile(folder))) {
            setExecutionState(tr("ready"),
                              tr("Could not open %1").arg(QDir::toNativeSeparators(folder)));
        }
    });
}

CodeEditor* MainWindow::currentEditor() const {
    return qobject_cast<CodeEditor*>(activeEditorTabs()->currentWidget());
}

void MainWindow::moveEditorToPane(CodeEditor* editor, QTabWidget* target) {
    if (editor == nullptr || target == nullptr) {
        return;
    }
    QTabWidget* source = target == editor_tabs_ ? editor_tabs_secondary_ : editor_tabs_;
    if (source == nullptr) {
        return;
    }
    const int index = source->indexOf(editor);
    if (index < 0) {
        // Not open at all: put it in the target rather than silently doing nothing.
        adoptEditor(editor);
        return;
    }
    const QString caption = source->tabText(index);
    source->removeTab(index);
    target->addTab(editor, caption);
    target->setCurrentWidget(editor);
}

void MainWindow::splitEditor() {
    if (editor_tabs_ == nullptr || editor_tabs_secondary_ == nullptr) {
        return;
    }
    if (CodeEditor* editor = currentEditor(); editor != nullptr) {
        moveEditorToPane(editor, editor_tabs_secondary_);
    }
    editor_tabs_secondary_->show();
    editor_split_ = true;
    // A split with an empty left half is a document and a blank rectangle. A fresh
    // document is what makes the split usable in the next keystroke.
    if (editor_tabs_->count() == 0) {
        newFile();
    }
    refreshDocumentState();
    setExecutionState(tr("ready"), tr("Editor split"));
}

void MainWindow::closeSplit() {
    if (editor_tabs_secondary_ == nullptr) {
        return;
    }
    // Documents first, then the pane: hiding it with tabs inside would leave them
    // open where nothing can reach them.
    while (editor_tabs_secondary_->count() > 0) {
        auto* editor = qobject_cast<CodeEditor*>(editor_tabs_secondary_->widget(0));
        const QString caption = editor_tabs_secondary_->tabText(0);
        editor_tabs_secondary_->removeTab(0);
        if (editor != nullptr) {
            editor_tabs_->addTab(editor, caption);
            editor_tabs_->setCurrentWidget(editor);
        }
    }
    editor_tabs_secondary_->hide();
    editor_split_ = false;
    refreshDocumentState();
    setExecutionState(tr("ready"), tr("Split closed"));
}

void MainWindow::moveTabToOtherPane() {
    if (editor_tabs_secondary_ == nullptr) {
        return;
    }
    CodeEditor* editor = currentEditor();
    if (editor == nullptr) {
        return;
    }
    if (editor_tabs_secondary_->isVisible() && editor_tabs_secondary_->count() == 1 &&
        editor_tabs_secondary_->indexOf(editor) >= 0) {
        // Moving the only document out of the split is closing it, which is what
        // the user meant whether or not they said so.
        closeSplit();
        return;
    }
    if (!editor_tabs_secondary_->isVisible()) {
        editor_tabs_secondary_->show();
        editor_split_ = true;
    }
    const bool in_secondary = editor_tabs_secondary_->indexOf(editor) >= 0;
    moveEditorToPane(editor, in_secondary ? static_cast<QTabWidget*>(editor_tabs_)
                                          : static_cast<QTabWidget*>(editor_tabs_secondary_));
    if (editor_tabs_secondary_->count() == 0) {
        editor_tabs_secondary_->hide();
        editor_split_ = false;
    }
    refreshDocumentState();
}

QStringList MainWindow::secondaryFilePaths() const {
    QStringList paths;
    if (editor_tabs_secondary_ == nullptr) {
        return paths;
    }
    for (int index = 0; index < editor_tabs_secondary_->count(); ++index) {
        const QString path = pathOf(qobject_cast<CodeEditor*>(editor_tabs_secondary_->widget(index)));
        if (!path.isEmpty()) {
            paths << path;
        }
    }
    return paths;
}

void MainWindow::runBothPanes() {
    auto* left = qobject_cast<CodeEditor*>(editor_tabs_->currentWidget());
    auto* right = editor_tabs_secondary_ != nullptr
                      ? qobject_cast<CodeEditor*>(editor_tabs_secondary_->currentWidget())
                      : nullptr;
    if (left == nullptr || right == nullptr || !editor_tabs_secondary_->isVisible()) {
        setExecutionState(tr("ready"),
                          tr("Open two documents side by side first \u2014 File > Split Editor Right"));
        return;
    }

    // Synchronous, and the wait cursor says so: the interpreter's own budget bounds
    // a runaway program, so the worst case is a wait rather than a hang, and two
    // live runners on one canvas could not attribute the ink to either program.
    QApplication::setOverrideCursor(Qt::WaitCursor);
    QList<BenchResult> results;
    results.append(runHeadless(languageOf(left), nameOf(left), left->toPlainText()));
    results.append(runHeadless(languageOf(right), nameOf(right), right->toPlainText()));
    QApplication::restoreOverrideCursor();

    clearOutput();
    appendOutput(comparisonTable(results));
    // Each program's own output, attributed: the table says *how much*, this says
    // *what*, and a benchmark that only gave numbers would make the two programs
    // indistinguishable the moment they printed anything.
    for (const BenchResult& result : results) {
        appendOutput(tr("\n%1 (%2):\n").arg(result.name, result.language));
        appendOutput(result.output.isEmpty() ? tr("  (no output)\n") : result.output + QLatin1Char('\n'));
    }
    setExecutionState(tr("ready"), tr("Compared both panes"));
}

QStringList MainWindow::openFilePaths() const {
    QStringList paths;
    for (int index = 0; index < editor_tabs_->count(); ++index) {
        const QString path = pathOf(qobject_cast<CodeEditor*>(editor_tabs_->widget(index)));
        if (!path.isEmpty()) {
            paths << path;
        }
    }
    return paths;
}

void MainWindow::adoptEditor(CodeEditor* editor) {
    editor_tabs_->addTab(editor, nameOf(editor));
    editor_tabs_->setCurrentIndex(editor_tabs_->indexOf(editor));

    // A tab created after a theme was applied starts in that theme. Without
    // this, every new document after the first would be syntax-coloured for the
    // light theme while the window around it is dark.
    if (editor->highlighter() != nullptr) {
        const themes::Colours resolved =
            themes::resolve(themes::byName(theme_name_), high_contrast_);
        SyntaxColors colours;
        colours.keyword = resolved.keyword;
        colours.comment = resolved.comment;
        colours.string = resolved.string;
        colours.number = resolved.number;
        colours.directive = resolved.function;
        editor->highlighter()->setColors(colours);
        editor->setDiagnosticColors(resolved.error_color, resolved.warning_color);
    }
    // And the editor's own customisations, for the same reason: a tab opened
    // after Preferences was used has to look like the tabs that were already
    // open.
    editor->applySettings(editor_settings_);

    // A document's breakpoints belong to its file, not to the tab: reopening a
    // program brings back the points set in an earlier session. An untitled
    // buffer keeps its set in memory only -- there is no path to hang it on.
    const QString document_path = pathOf(editor);
    if (!document_path.isEmpty()) {
        QSettings breakpoint_settings;
        editor->setBreakpoints(breakpoints::load(breakpoint_settings, document_path));
    }
    connect(editor, &CodeEditor::breakpointsChanged, this, [editor] {
        QSettings breakpoint_settings;
        breakpoints::save(breakpoint_settings, pathOf(editor), editor->breakpoints());
    });
    // The outline follows the text, on the same debounce as the checker.
    connect(editor->document(), &QTextDocument::contentsChanged, this, [this, editor] {
        if (editor == currentEditor() && outline_timer_ != nullptr) {
            outline_timer_->start();
        }
    });

    connect(editor, &CodeEditor::cursorMoved, this,
            [this, editor](int line, int column) {
                // Only the visible editor drives the status bar. A programmatic
                // move in a background tab would otherwise rewrite the position
                // the user is watching, for a document they cannot see.
                if (editor == currentEditor()) {
                    position_badge_->setText(
                        tr("Ln %1, Col %2").arg(line).arg(column));
                }
            });
    connect(editor->document(), &QTextDocument::modificationChanged, this,
            [this, editor](bool) {
                updateTabLabel(editor);
                // The window title carries the same marker, so a document that
                // becomes dirty while it is the visible one has to re-title the
                // window. Guarded on the current editor so that an edit in a
                // background tab cannot rename the window the user is looking at.
                if (editor == currentEditor()) {
                    refreshDocumentState();
                }
            });
    // The find bar's match count is a statement about the document, so it has to
    // be stale-proof: a count that only refreshed when the term changed would
    // still say "4 matches" after two of them were deleted.
    connect(editor, &QPlainTextEdit::textChanged, this, [this, editor] {
        if (find_bar_ != nullptr && editor == currentEditor()) {
            find_bar_->refresh();
        }
    });

    updateTabLabel(editor);
    refreshDocumentState();
}

void MainWindow::updateTabLabel(CodeEditor* editor) {
    // Whichever pane holds the document: a caption that was only ever written to
    // the main pane's tab bar left a document in the split without the unsaved
    // marker, and with its old name after a Save As.
    QTabWidget* pane = paneOf(editor);
    if (pane == nullptr) {
        return;
    }
    const int index = pane->indexOf(editor);
    if (index < 0) {
        return;
    }
    // A dot rather than the conventional asterisk: the tab bar already uses `*`
    // nowhere, but a leading `*` next to a file name reads as a wildcard, and this
    // is a marker for "unsaved", not "matches anything".
    const QString marker = editor->document()->isModified() ? tr(" \u25CF") : QString{};
    pane->setTabText(index, nameOf(editor) + marker);
    pane->setTabToolTip(index, pathOf(editor));
}

void MainWindow::refreshDocumentState() {
    const QString base = tr("Time Warp Universe v%1").arg(TIME_WARP_VERSION);
    CodeEditor* editor = currentEditor();
    if (editor == nullptr) {
        setWindowTitle(base);
        language_badge_->setText(QStringLiteral("\u2014"));
        position_badge_->setText(QString{});
        breadcrumb_->setText(QString{});
        if (find_bar_ != nullptr) {
            find_bar_->setEditor(nullptr);
        }
        if (debug_panel_ != nullptr) {
            debug_panel_->setAvailable(false, tr("Open a document to debug it."));
        }
        if (terminal_widget_ != nullptr) {
            terminal_widget_->setWorkingDirectory(QDir::homePath());
        }
        return;
    }

    const QString path = pathOf(editor);
    // The terminal follows the document, the way a build command should: the
    // shell is already there when the user switches to its tab.
    if (terminal_widget_ != nullptr) {
        terminal_widget_->setWorkingDirectory(path.isEmpty() ? QDir::homePath()
                                                             : QFileInfo{path}.absolutePath());
    }
    setWindowTitle(editor->document()->isModified()
                       ? tr("%1 \u2014 %2*").arg(base, nameOf(editor))
                       : tr("%1 \u2014 %2").arg(base, nameOf(editor)));
    // A CHIP-8 document is a program but not one of the ten languages, so it has a
    // name of its own and no colouring: the listing is hex and mnemonics, and the
    // language rules would paint half of it as BASIC.
    const bool chip8 = isChip8Document(editor);
    language_badge_->setText(chip8 ? tr("CHIP-8") : displayName(languageOf(editor)));
    // The highlighter follows the document's language. Done here, in the one
    // place that already answers "what language is this document?", so a rename
    // that changes the language cannot recolour every tab but this one.
    editor->setLanguage(chip8 ? Language::Unknown : languageOf(editor));
    // Same reasoning for the find bar: it searches the document the user is
    // looking at, and switching tabs has to move it.
    if (find_bar_ != nullptr) {
        find_bar_->setEditor(editor);
    }
    if (debug_panel_ != nullptr) {
        // Every language can stop now: the line-loop languages at a statement,
        // Logo at a top-level statement, Smalltalk at a message send and Forth at a
        // token. The call stack remains the Scheme machine's own.
        debug_panel_->setAvailable(true, QString{});
        debug_panel_->setLineNumber(editor->currentLine());
    }
    position_badge_->setText(
        tr("Ln %1, Col %2").arg(editor->currentLine()).arg(editor->currentColumn()));
    breadcrumb_->setText(path.isEmpty() ? nameOf(editor) : QDir::toNativeSeparators(path));

    // Syncing the combo emits `currentIndexChanged`, which would write the
    // language of the tab we just left onto the one we just entered. Blocking the
    // signal during the sync is what makes this a display of the document rather
    // than an edit of it.
    const QSignalBlocker blocker{language_combo_};
    const int index = language_combo_->findData(settingsKey(languageOf(editor)));
    if (index >= 0) {
        language_combo_->setCurrentIndex(index);
    }
}

CodeEditor* MainWindow::newFile() {
    auto* editor = new CodeEditor{editor_tabs_};
    ++untitled_count_;
    editor->setProperty(kUntitledLabelProperty,
                        untitled_count_ == 1
                            ? tr("untitled")
                            : tr("untitled %1").arg(untitled_count_));
    adoptEditor(editor);
    editor->setFocus();
    setExecutionState(tr("ready"), tr("New file"));
    return editor;
}

bool MainWindow::openFile(const QString& path, OpenFailure failure) {
    if (path.isEmpty()) {
        return false;
    }
    const QString absolute = QFileInfo{path}.absoluteFilePath();

    // Raise the existing tab rather than loading a second copy. Two copies of one
    // file means the last save wins and the other window's edits vanish, which is
    // the kind of data loss that has no undo. The split is searched too: a file
    // open on the right is the same file.
    for (CodeEditor* existing : allEditors()) {
        if (existing != nullptr && pathOf(existing) == absolute) {
            QTabWidget* pane = paneOf(existing);
            if (pane != nullptr) {
                pane->setCurrentWidget(existing);
            }
            existing->setFocus();
            // Raising a tab is using the file, so it belongs at the top of the
            // recent list too. Otherwise re-opening a file from the list would
            // leave the list in the order it already had.
            noteRecentFile(absolute);
            return true;
        }
    }

    QFile file{absolute};
    if (!file.open(QIODevice::ReadOnly)) {
        const QString reason = file.errorString();
        if (failure == OpenFailure::ReportToUser) {
            QMessageBox::warning(this, tr("Open failed"),
                                 tr("Cannot read %1.\n\n%2")
                                     .arg(QDir::toNativeSeparators(absolute), reason));
        }
        setExecutionState(tr("ready"),
                          tr("Could not open %1: %2")
                              .arg(QFileInfo{absolute}.fileName(), reason));
        return false;
    }
    QByteArray bytes = file.readAll();
    file.close();

    // A CHIP-8 ROM is bytes, not UTF-8: the codec keeps 0x0D and 0xA0 through the
    // document, which would otherwise save back as 0x0A and 0x20. A listing is
    // ordinary text and takes the path below.
    QString text = isChip8RomFile(absolute) ? romBytesToText(bytes)
                                            : QString::fromUtf8(bytes);
    // A byte-order mark is not part of the program. Left in place it is an
    // invisible first character, so the first token of the first line fails to
    // parse with an error pointing at a column that looks empty.
    if (text.startsWith(QChar{0xFEFF})) {
        text.remove(0, 1);
    }

    auto* editor = new CodeEditor{editor_tabs_};
    editor->setPlainText(text);
    // A binary ROM opens read-only: its bytes are not source, and a keystroke in
    // it would be a corrupt program waiting to be saved. A listing in the same
    // extension is text and stays editable.
    if (isChip8RomFile(absolute) && bytes.contains('\0')) {
        editor->setReadOnly(true);
    }
    editor->setProperty(kFilePathProperty, absolute);
    adoptEditor(editor);
    // `setPlainText` already clears the modified flag; being explicit means a
    // future change to how the text is loaded cannot make a just-opened file look
    // dirty and prompt for a save it does not need.
    editor->document()->setModified(false);
    updateTabLabel(editor);
    editor->setFocus();
    noteRecentFile(absolute);

    setExecutionState(tr("ready"),
                      tr("Opened %1").arg(QFileInfo{absolute}.fileName()));
    return true;
}

bool MainWindow::openFileDialog() {
    const QString path = QFileDialog::getOpenFileName(this, tr("Open file"),
                                                      defaultFileDialogDir(),
                                                      openFileFilter());
    return path.isEmpty() ? false : openFile(path);
}

bool MainWindow::writeDocument(CodeEditor* editor, const QString& path) {
    // QSaveFile writes a temporary and renames it over the original, so a failed
    // or interrupted save leaves the previous contents intact. A plain QFile would
    // have truncated the user's program to zero bytes before discovering it could
    // not write the rest.
    QSaveFile file{path};
    if (!file.open(QIODevice::WriteOnly)) {
        QMessageBox::warning(this, tr("Save failed"),
                             tr("Cannot write %1.\n\n%2")
                                 .arg(QDir::toNativeSeparators(path),
                                      file.errorString()));
        return false;
    }
#ifdef __EMSCRIPTEN__
    const int saved_revision = editor->document()->revision();
#endif
    const QByteArray bytes = isChip8RomFile(path)
                                 ? romTextToBytes(editor->toPlainText())
                                 : editor->toPlainText().toUtf8();
    if (file.write(bytes) != bytes.size() || !file.commit()) {
        QMessageBox::warning(this, tr("Save failed"),
                             tr("Could not write %1.").arg(QDir::toNativeSeparators(path)));
        return false;
    }

    editor->setProperty(kFilePathProperty, path);
    // A file that has just been saved under a name is a file the user will want
    // back, which is what the recent list is for.
    noteRecentFile(path);
    // Breakpoints follow the document to its new name: they were set against this
    // program, and Save As is the same program.
    QSettings breakpoint_settings;
    breakpoints::save(breakpoint_settings, path, editor->breakpoints());
#ifdef __EMSCRIPTEN__
    // A save is the moment the user expects the file to be durable. In the browser
    // "durable" means IndexedDB confirmed it, not that the in-memory write returned.
    QPointer<CodeEditor> editor_guard{editor};
    QPointer<MainWindow> window_guard{this};
    const bool was_enabled = isEnabled();
    setEnabled(false);
    setExecutionState(tr("busy"), tr("Saving to browser storage..."));
    const bool durable = wasm::saveNow();
    if (window_guard.isNull()) {
        return durable;
    }
    setEnabled(was_enabled);
    if (editor_guard.isNull()) {
        return durable;
    }
    const bool unchanged = editor_guard->document()->revision() == saved_revision;
#else
    constexpr bool durable = true;
    constexpr bool unchanged = true;
#endif
    // Keep the modified marker until the browser has confirmed the IndexedDB write.
    // If it failed, the in-memory copy remains available and the user can retry.
    if (durable && unchanged) {
        editor->document()->setModified(false);
    }
    // The new path may name a different language -- saving `untitled` as `draw.logo`
    // has to turn it into a Logo document -- so the label, the badges and the
    // language selector are all refreshed from the path that just changed.
    updateTabLabel(editor);
    refreshDocumentState();
    if (!durable) {
        setExecutionState(
            tr("error"),
            tr("Saved in memory only; browser storage failed. The document remains unsaved."));
        return false;
    }
    if (!unchanged) {
        setExecutionState(
            tr("ready"),
            tr("Saved %1, but newer edits remain unsaved.")
                .arg(QFileInfo{path}.fileName()));
        return false;
    }
    setExecutionState(tr("ready"), tr("Saved %1").arg(QFileInfo{path}.fileName()));
    return true;
}

bool MainWindow::saveDocument(CodeEditor* editor) {
    if (editor == nullptr) {
        return false;
    }
    const QString path = pathOf(editor);
    return path.isEmpty() ? saveDocumentAs(editor) : writeDocument(editor, path);
}

bool MainWindow::saveDocumentAs(CodeEditor* editor) {
    if (editor == nullptr) {
        return false;
    }
    QString suggested = pathOf(editor);
    if (suggested.isEmpty()) {
        // Suggest the default language's own extension, so accepting the default
        // name produces a file the IDE recognises instead of one it calls BASIC
        // because it cannot tell.
        suggested = QStringLiteral("%1.%2")
                        .arg(nameOf(editor).replace(QLatin1Char(' '), QLatin1Char('_')),
                             extensions(defaultLanguage()).first());
    }
    const QString start = QDir{defaultFileDialogDir()}.filePath(suggested);
    const QString path = QFileDialog::getSaveFileName(this, tr("Save as"), start,
                                                      openFileFilter());
    return path.isEmpty() ? false : writeDocument(editor, path);
}

bool MainWindow::saveCurrentFile() { return saveDocument(currentEditor()); }

bool MainWindow::saveCurrentFileAs() { return saveDocumentAs(currentEditor()); }

bool MainWindow::maybeSave(CodeEditor* editor) {
    if (editor == nullptr || !editor->document()->isModified()) {
        return true;
    }
    const QMessageBox::StandardButton choice = QMessageBox::warning(
        this, tr("Unsaved changes"),
        tr("%1 has unsaved changes.\n\nSave before closing it?").arg(nameOf(editor)),
        QMessageBox::Save | QMessageBox::Discard | QMessageBox::Cancel, QMessageBox::Save);

    if (choice == QMessageBox::Cancel) {
        return false;
    }
    if (choice == QMessageBox::Discard) {
        return true;
    }
    return saveDocument(editor);
}

bool MainWindow::isScratchOnly(const QTabWidget* pane, int index) {
    if (pane == nullptr || pane->count() != 1 || index < 0 || index >= pane->count()) {
        return false;
    }
    const auto* editor = qobject_cast<const CodeEditor*>(pane->widget(index));
    return editor != nullptr && pathOf(editor).isEmpty() && editor->document()->isEmpty() &&
           !editor->document()->isModified();
}

bool MainWindow::closeTab(int index) { return closeTabIn(editor_tabs_, index); }

bool MainWindow::closeTabIn(QTabWidget* pane, int index) {
    // An out-of-range index is refused explicitly. `removeTab` treats one as a
    // no-op rather than an error, so without this check the call would report
    // success for a tab that was never there.
    if (pane == nullptr || index < 0 || index >= pane->count()) {
        return false;
    }
    // Closing the lone blank scratch document would only put an identical one back,
    // and the language the user has just chosen would go with it, so it is kept.
    // The second pane has no such rule: a pane with no documents closes the split.
    if (pane == editor_tabs_ && isScratchOnly(pane, index)) {
        return true;
    }
    auto* editor = qobject_cast<CodeEditor*>(pane->widget(index));
    if (!maybeSave(editor)) {
        return false;
    }

    pane->removeTab(index);
    if (editor != nullptr) {
        // `removeTab` detaches the page but does not delete it, so without this the
        // document and its undo history stay alive until the window closes.
        editor->deleteLater();
    }

    if (pane == editor_tabs_) {
        // An editor area of empty grey reads as a window that has broken rather
        // than as a working IDE, so closing the last document opens a new one.
        if (pane->count() == 0) {
            newFile();
        }
    } else if (pane->count() == 0) {
        // The same reasoning answered the other way: the split exists to show two
        // documents, so its emptied pane closes rather than staying grey.
        editor_tabs_secondary_->hide();
        editor_split_ = false;
    }
    refreshDocumentState();
    return true;
}

bool MainWindow::closeOtherTabs(QTabWidget* pane, int keep) {
    if (pane == nullptr || keep < 0 || keep >= pane->count()) {
        return false;
    }
    return closeDocuments(pane, keep);
}

bool MainWindow::closeAllTabs(QTabWidget* pane) {
    if (pane == nullptr) {
        return false;
    }
    // Close All on the lone blank scratch document is the same request as closing
    // it: there is nothing else to remove and its settings are worth keeping.
    if (pane == editor_tabs_ && isScratchOnly(pane, 0)) {
        return true;
    }
    return closeDocuments(pane, -1);
}

bool MainWindow::closeDocuments(QTabWidget* pane, int keep) {
    QList<CodeEditor*> doomed;
    for (int index = 0; index < pane->count(); ++index) {
        if (index == keep) {
            continue;
        }
        if (auto* editor = qobject_cast<CodeEditor*>(pane->widget(index))) {
            doomed.append(editor);
        }
    }

    // Every prompt comes before any removal: a Cancel halfway through a Close All
    // would otherwise leave the window in a state the user never chose.
    for (CodeEditor* editor : doomed) {
        if (!maybeSave(editor)) {
            return false;
        }
    }

    for (CodeEditor* editor : doomed) {
        const int index = pane->indexOf(editor);
        if (index < 0) {
            continue;
        }
        pane->removeTab(index);
        editor->deleteLater();
    }

    if (pane == editor_tabs_) {
        // The scratch tab above is the one case that ends with a document already
        // open; everything else ends here with a fresh one.
        if (pane->count() == 0) {
            newFile();
        }
    } else if (pane->count() == 0) {
        editor_tabs_secondary_->hide();
        editor_split_ = false;
    }
    refreshDocumentState();
    return true;
}

bool MainWindow::closeCurrentTab() {
    // The document the user is working in decides the pane: a tab closed from the
    // split's right-hand side is the one that goes.
    QTabWidget* pane = activeEditorTabs();
    return closeTabIn(pane, pane->currentIndex());
}

}  // namespace timewarp::ui
