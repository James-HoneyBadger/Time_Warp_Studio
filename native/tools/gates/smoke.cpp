// SPDX-License-Identifier: AGPL-3.0-only
//
// Every example program, through the engines the IDE runs.
//
// This answers "do the examples run". It exists because five languages once ran
// "successfully" and produced no ink at all: a program that exits cleanly and
// draws nothing is the failure users report, and it is invisible to every gate
// that only reads exit codes. So each program is run, and the ones that are
// *supposed* to draw are named and required to draw.

#include "gates.hpp"

#include "timewarp/lang/registry.hpp"

#include <string>
#include <vector>

#include <QDir>
#include <QDirIterator>
#include <QFile>
#include <QFileInfo>
#include <QMap>
#include <QSet>
#include <QTemporaryDir>

#include <cstdio>

namespace timewarp::gates {

namespace {

struct LanguageExamples {
    std::string key;
    std::string extension;
};

/// The languages the corpus covers, with the extension their examples use.
///
/// Both halves come from `timewarp/lang/registry.hpp` -- the key and the first
/// extension of each row -- because a second copy of "what extension is Logo" is
/// how the smoke gate and the IDE end up disagreeing about which files are examples.
/// CHIP-8 is the one machine whose programs this harness can run, and it is appended
/// below because it is not a row in that table.
std::vector<LanguageExamples> language_examples() {
    std::vector<LanguageExamples> languages;
    for (const timewarp::lang::LanguageRow& row : timewarp::lang::kLanguageTable) {
        languages.push_back(LanguageExamples{std::string{row.key},
                                             std::string{row.extensions.front()}});
    }
    // CHIP-8 is a machine of its own rather than a row in the registry, so its key
    // and extension are named here. Its twenty listings are the only machine programs
    // a language-shaped runner can drive: `time_warp_check --language chip8` calls the
    // engine directly, and every one of them has to draw.
    languages.push_back(LanguageExamples{"chip8", "ch8"});
    return languages;
}

/// Languages expected to draw nothing *as a language*: PILOT is a dialogue
/// language whose examples ask questions and print answers.
const QSet<QString>& textOnly() {
    static const QSet<QString> languages{QStringLiteral("pilot")};
    return languages;
}

/// Examples the harness does not run: they use what the native ports added and the
/// reference never had, so running them here would measure the reference's gaps.
/// They are not skipped silently -- `lang_tests` runs each of them and asserts it
/// draws, which is the same gate on the other side of the port.
const QSet<QString>& nativeOnly() {
    static const QSet<QString> examples{QStringLiteral("basic/star_patrol.bas")};
    return examples;
}

/// The examples that must produce ink. Most examples are text programs -- a budget
/// tracker, a quiz -- and asserting that they draw would be asserting something
/// false. Adding a drawing example means adding it here: a stroke count of zero
/// for a name on this list is a failure.
const QSet<QString>& drawingExamples() {
    static const QSet<QString> examples{
        QStringLiteral("basic/math_explorer.bas"),
        QStringLiteral("apl/sensor_readings.apl"),
        QStringLiteral("basic/gradebook.bas"),
        QStringLiteral("comal/results_table.comal"),
        QStringLiteral("focal/numerics.foc"),
        QStringLiteral("basic/space_simulation.bas"),
        QStringLiteral("basic/observatory.bas"),
        QStringLiteral("logo/community_campus.logo"),
        QStringLiteral("logo/constellation.logo"),
        QStringLiteral("logo/fractal_forest.logo"),
        QStringLiteral("logo/fractal_gallery.logo"),
        QStringLiteral("logo/galaxy.logo"),
        QStringLiteral("logo/geometric_artistry.logo"),
        QStringLiteral("logo/hello.logo"),
        QStringLiteral("logo/mandala.logo"),
        QStringLiteral("logo/spirograph.logo"),
        QStringLiteral("logo/turtle_3d.logo"),
        QStringLiteral("comal/turtle_art.comal"),
        QStringLiteral("rexx/turtle_spiral.rexx"),
        QStringLiteral("scheme/turtle_polygons.scm"),
        QStringLiteral("focal/square.foc"),
        QStringLiteral("apl/arrays_and_turtle.apl"),
        QStringLiteral("smalltalk/shapes.st"),
        // The showcases: each draws as well as prints, so a silent run is a broken
        // run for all of them.
        QStringLiteral("apl/showcase.apl"),
        QStringLiteral("basic/showcase.bas"),
        QStringLiteral("comal/showcase.comal"),
        QStringLiteral("focal/showcase.foc"),
        QStringLiteral("logo/showcase.logo"),
        QStringLiteral("pilot/showcase.pilot"),
        QStringLiteral("rexx/showcase.rexx"),
        QStringLiteral("scheme/showcase.scm"),
        QStringLiteral("smalltalk/showcase.st"),
        QStringLiteral("forth/showcase.fs"),
        QStringLiteral("forth/turtle.fs"),
    };
    return examples;
}

std::optional<QString> readProgram(const QString& path) {
    QFile file{path};
    if (!file.open(QIODevice::ReadOnly)) {
        return std::nullopt;
    }
    return QString::fromUtf8(file.readAll());
}

/// The answers that take a PILOT lesson's *matching* branch: for each `A:` unit,
/// the first alternative of the `M:` units that follow it, and `x` where there is
/// none.
///
/// A run with no keyboard answers every prompt with the empty line, so every `TN:`
/// path is taken and the `TY:`/`Y:` lines beside them are never executed. That is
/// how `math_drill.pilot` shipped with twenty `IF … THEN` units the engine rejects,
/// and how `number_game.pilot` shipped unable to accept a correct guess: the gate
/// reached only the wrong-answer branch. Running each lesson a second time with the
/// answer that matches makes those lines part of the gate.
///
/// A lesson often offers `HINT` before the answer, and answering `HINT` walks the
/// coaching path instead of the scored one, so the control words are skipped and
/// the first real alternative is used.
QString pilotAnswers(const QString& source) {
    static const QSet<QString> control{QStringLiteral("HINT"), QStringLiteral("HELP"),
                                       QStringLiteral("QUIT"), QStringLiteral("?")};
    const QStringList lines = source.split(QLatin1Char('\n'));
    QStringList answers;
    for (qsizetype index = 0; index < lines.size(); ++index) {
        const QString unit = lines.at(index).trimmed();
        const QString upper = unit.toUpper();
        if (!upper.startsWith(QLatin1String("A:")) &&
            !upper.startsWith(QLatin1String("ACCEPT:"))) {
            continue;
        }
        QString answer = QStringLiteral("x");
        for (qsizetype next = index + 1; next < lines.size(); ++next) {
            const QString candidate = lines.at(next).trimmed();
            const QString spelled = candidate.toUpper();
            if (spelled.startsWith(QLatin1String("A:")) ||
                spelled.startsWith(QLatin1String("ACCEPT:"))) {
                break;
            }
            if (!spelled.startsWith(QLatin1String("M:")) &&
                !spelled.startsWith(QLatin1String("MATCH:"))) {
                continue;
            }
            const QString first = candidate.mid(candidate.indexOf(QLatin1Char(':')) + 1)
                                      .split(QLatin1Char(','), Qt::SkipEmptyParts)
                                      .value(0)
                                      .trimmed();
            if (!first.isEmpty() && !control.contains(first.toUpper())) {
                answer = first;
                break;
            }
        }
        answers.append(answer);
    }
    return answers.isEmpty() ? QString{} : answers.join(QLatin1Char('\n')) + QLatin1Char('\n');
}

}  // namespace

int runSmoke(const QStringList& arguments) {
    bool verbose = false;
    int timeout_seconds = 90;
    for (int index = 0; index < arguments.size(); ++index) {
        const QString& argument = arguments.at(index);
        if (argument == QLatin1String("--verbose")) {
            verbose = true;
        } else if (argument == QLatin1String("--timeout") && index + 1 < arguments.size()) {
            timeout_seconds = arguments.at(++index).toInt();
        } else if (argument.startsWith(QLatin1String("--timeout="))) {
            timeout_seconds = argument.section(QLatin1Char('='), 1).toInt();
        } else {
            std::fprintf(stderr, "smoke: unknown argument %s\n", qPrintable(argument));
            return 2;
        }
    }
    if (timeout_seconds <= 0) {
        timeout_seconds = 90;
    }

    const std::optional<QString> check = locateBinary(QStringLiteral("time_warp_check"));
    if (!check.has_value()) {
        std::fprintf(stderr,
                     "time_warp_check was not found; build it with "
                     "`cmake --build native/build --target time_warp_check`\n");
        return 1;
    }

    const QString root = repositoryRoot();
    // One scratch directory for the right-answer pass, so a run of ninety-four
    // programs leaves nothing behind on the checkout.
    QTemporaryDir answers_directory;
    struct Counts {
        int passed = 0;
        int failed = 0;
        long long strokes = 0;
    };
    QMap<QString, Counts> counts;
    QStringList failures;
    int ran = 0;

    for (const LanguageExamples& language : language_examples()) {
        const QString key = QString::fromStdString(language.key);
        counts.insert(key, Counts{});
        const QString folder = QDir{root}.filePath(QStringLiteral("Examples"));
        QDirIterator iterator{folder,
                              {QStringLiteral("*.") + QString::fromStdString(language.extension)},
                              QDir::Files, QDirIterator::Subdirectories};
        QStringList paths;
        while (iterator.hasNext()) {
            paths.append(iterator.next());
        }
        paths.sort();

        for (const QString& path : paths) {
            // The path below `Examples`, not the bare file name: a language may keep
            // programs in more than one folder, and two `showcase.bas` files must not
            // answer to one identifier.
            const QString identifier =
                QFileInfo{path}.absoluteFilePath().mid(folder.size() + 1);
            if (nativeOnly().contains(identifier)) {
                continue;
            }
            ++ran;
            const std::optional<QString> source = readProgram(path);
            if (!source.has_value()) {
                ++counts[key].failed;
                failures.append(identifier + QStringLiteral(": cannot be read"));
                continue;
            }
            const Outcome outcome = runProgram(*check, key, *source, timeout_seconds * 1000);
            counts[key].strokes += outcome.drawings;

            // A program that did not run at all is the first thing to report, and
            // it is a different failure from one that ran and produced no drawing.
            if (!outcome.finished || !outcome.fatal.isEmpty()) {
                ++counts[key].failed;
                failures.append(identifier + QStringLiteral(": ") +
                                (outcome.fatal.isEmpty()
                                     ? outcome.errors.join(QStringLiteral("; "))
                                     : outcome.fatal));
                continue;
            }
            if (!outcome.errors.isEmpty()) {
                ++counts[key].failed;
                failures.append(identifier + QStringLiteral(": ") +
                                outcome.errors.first().trimmed());
                continue;
            }

            // Drawing is expected only where it is real: see `drawingExamples()`.
            // CHIP-8 is the exception that needs no list: the machine has no text
            // mode, so a CHIP-8 program that drew nothing did nothing.
            const bool must_draw = drawingExamples().contains(identifier) || key == "chip8";
            if (must_draw && outcome.drawings == 0) {
                ++counts[key].failed;
                failures.append(identifier + QStringLiteral(
                                                ": ran but drew nothing, and it is "
                                                "expected to draw"));
                continue;
            }
            if (!must_draw && textOnly().contains(key) && outcome.drawings != 0) {
                ++counts[key].failed;
                failures.append(identifier +
                                QStringLiteral(": expected no drawing, got %1 strokes")
                                    .arg(outcome.drawings));
                continue;
            }

            // PILOT is the dialogue language: a lesson's other half is behind its
            // answers. See `pilotAnswers()`.
            if (key == QLatin1String("pilot")) {
                const QString answers = pilotAnswers(*source);
                if (!answers.isEmpty()) {
                    const QString answers_path =
                        answers_directory.filePath(QLatin1String("answers.txt"));
                    QFile answers_file{answers_path};
                    if (!answers_file.open(QIODevice::WriteOnly | QIODevice::Truncate)) {
                        ++counts[key].failed;
                        failures.append(identifier +
                                        QStringLiteral(": cannot write its answers file"));
                        continue;
                    }
                    answers_file.write(answers.toUtf8());
                    answers_file.close();
                    const Outcome matched =
                        runProgram(*check, key, *source, timeout_seconds * 1000,
                                   answers_path);
                    if (!matched.finished || !matched.fatal.isEmpty()) {
                        ++counts[key].failed;
                        failures.append(identifier +
                                        QStringLiteral(": answered correctly, ") +
                                        (matched.fatal.isEmpty()
                                             ? matched.errors.join(QStringLiteral("; "))
                                             : matched.fatal));
                        continue;
                    }
                    if (!matched.errors.isEmpty()) {
                        ++counts[key].failed;
                        failures.append(
                            identifier +
                            QStringLiteral(": reported an error on its right-answer path: ") +
                            matched.errors.first().trimmed());
                        continue;
                    }
                }
            }

            ++counts[key].passed;
            if (verbose) {
                std::fprintf(out(), "  ok  %s  (%d strokes)\n", qPrintable(identifier),
                            outcome.drawings);
            }
        }
    }

    std::fprintf(out(), "%-10s %6s %6s %8s\n", "language", "passed", "failed", "strokes");
    for (const LanguageExamples& language : language_examples()) {
        const QString key = QString::fromStdString(language.key);
        const Counts& entry = counts[key];
        std::fprintf(out(), "%-10s %6d %6d %8lld\n", language.key.c_str(), entry.passed,
                    entry.failed, entry.strokes);
    }

    if (!failures.isEmpty()) {
        std::fprintf(stderr, "\n%d failure(s):\n", static_cast<int>(failures.size()));
        for (const QString& failure : failures) {
            std::fprintf(stderr, "  %s\n", qPrintable(failure));
        }
        return 1;
    }
    if (!quiet()) {
        std::fprintf(out(), "\nall %d example programs ran\n", ran);
    }
    return 0;
}

}  // namespace timewarp::gates
