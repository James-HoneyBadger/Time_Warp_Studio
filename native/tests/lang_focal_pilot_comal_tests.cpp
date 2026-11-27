// SPDX-License-Identifier: AGPL-3.0-only
//
// FOCAL, PILOT and COMAL.

#include "lang/support.hpp"

namespace tw::lang_tests {

// Read by this file only: it arrived here with the cases that need it.

struct FocalRun {
    std::vector<std::string> output;
    std::vector<std::string> prompts;
    RecordingHost host;
};

FocalRun run_focal(std::string_view source, std::vector<std::string> inputs = {"4"}) {
    FocalRun run;
    Interpreter interpreter{Language::Focal, run.host};
    std::size_t next = 0;
    run.prompts = {};
    interpreter.set_input_callback([&](const std::string& prompt) {
        run.prompts.push_back(prompt);
        if (next < inputs.size()) {
            return inputs[next++];
        }
        return std::string{"4"};
    });
    interpreter.load_program(source);
    interpreter.run();
    run.output = interpreter.output();
    return run;
}

struct PilotRun {
    std::vector<std::string> output;
    std::vector<std::string> prompts;
    RecordingHost host;
};

PilotRun run_pilot(std::string_view source, std::vector<std::string> inputs = {""},
                   std::string file_base = {}) {
    PilotRun run;
    Interpreter interpreter{Language::Pilot, run.host};
    std::size_t next = 0;
    interpreter.set_input_callback([&](const std::string& prompt) {
        run.prompts.push_back(prompt);
        if (next < inputs.size()) {
            return inputs[next++];
        }
        return std::string{};
    });
    // What the IDE sets before a run: the directory the program belongs to, which
    // is also the sandbox its file statements are confined to.
    if (!file_base.empty()) {
        interpreter.set_file_base(file_base);
    }
    interpreter.load_program(source);
    interpreter.run();
    run.output = interpreter.output();
    return run;
}

// ---------------------------------------------------------------------------
// FOCAL
// ---------------------------------------------------------------------------

void test_focal_type_prints_text_and_expressions() {
    const FocalRun run = run_focal(R"(01.10 T "X=",2+3)");
    TW_CHECK(contains(run.output, "X=5.00"));
    TW_CHECK(!any_error(run.output));
}

void test_focal_set_then_read_back() {
    const FocalRun run = run_focal("01.10 S X=2+3\n01.20 T \"X=\",X");
    TW_CHECK(contains(run.output, "X=5.00"));
}

void test_focal_format_directive_sets_decimal_places() {
    const FocalRun run = run_focal(R"(01.10 T %0,"R=",7/2)");
    TW_CHECK(contains(run.output, "R=4"));
}

void test_focal_bang_suppresses_the_newline_within_a_statement() {
    const FocalRun run = run_focal(R"(01.10 T "A"!"B")");
    TW_CHECK(contains(run.output, "AB"));
}

void test_focal_if_branches_on_the_sign() {
    for (const auto& [value, expected] :
         std::vector<std::pair<int, std::string>>{{-3, "NEG"}, {0, "ZERO"}, {5, "POS"}}) {
        const FocalRun run = run_focal("01.10 S X=" + std::to_string(value) +
                                       "\n01.20 IF (X) 1.40,1.30,1.50\n"
                                       "01.30 T \"ZERO\"\n01.40 T \"NEG\"\n01.50 T \"POS\"");
        TW_CHECK(contains(run.output, expected));
    }
}

void test_focal_if_omitted_targets_fall_through() {
    const FocalRun run = run_focal(
        "01.10 S X=5\n01.20 IF (X) ,,1.40\n01.30 T \"SKIPPED\"\n01.40 T \"DONE\"");
    TW_CHECK(contains(run.output, "DONE"));
    TW_CHECK(!contains(run.output, "SKIPPED"));
}

void test_focal_for_runs_the_rest_of_the_line() {
    const FocalRun run = run_focal("01.10 FOR I=1,3;T I");
    TW_CHECK(contains(run.output, "1.00"));
    TW_CHECK(contains(run.output, "2.00"));
    TW_CHECK(contains(run.output, "3.00"));
}

void test_focal_for_takes_a_step_and_a_limit() {
    const FocalRun run = run_focal("01.10 FOR I=0,2,6;T I;");
    TW_CHECK(contains(run.output, "0.00"));
    TW_CHECK(contains(run.output, "6.00"));
    TW_CHECK(!contains(run.output, "8.00"));
}

void test_focal_for_runs_turtle_statements() {
    const FocalRun run = run_focal("01.10 FOR I=1,4;FD 50;RT 90");
    TW_CHECK(!any_error(run.output));
    TW_CHECK_EQ(run.host.ops.size(), std::size_t{8});
    TW_CHECK_EQ(run.host.ops.front(), std::string{"forward 50"});
}

void test_focal_for_keeps_the_last_value_the_body_saw() {
    const FocalRun run = run_focal("01.10 FOR I=1,4;T I");
    TW_CHECK(contains(run.output, "4.00"));
    TW_CHECK(!contains(run.output, "5.00"));
}


// RETURN is this implementation's one addition to DEC's ten commands: a group that
// can hand control back before the end of the program. Without it a DO group is a
// one-way jump, and every group has to be written as if it were the last thing the
// program does.

void test_focal_return_ends_the_group_early() {
    const FocalRun run = run_focal(
        "01.10 T \"START\"\n"
        "01.20 DO 2.10\n"
        "01.30 T \"AFTER\"\n"
        "01.40 Q\n"
        "02.10 T \"GROUP\"\n"
        "02.20 RETURN\n"
        "02.30 T \"NEVER\"");
    TW_CHECK(contains(run.output, "START"));
    TW_CHECK(contains(run.output, "GROUP"));
    TW_CHECK(contains(run.output, "AFTER"));
    TW_CHECK(!contains(run.output, "NEVER"));
    TW_CHECK(!any_error(run.output));
}

void test_focal_return_nests_and_ends_the_line() {
    const FocalRun run = run_focal(
        "01.10 DO 2.10\n"
        "01.20 T \"DONE\"\n"
        "01.30 Q\n"
        "02.10 T \"OUTER\";DO 3.10;T \"BACK\"\n"
        "02.20 RETURN\n"
        "02.30 T \"NEVER-OUTER\"\n"
        "03.10 T \"INNER\";RETURN;T \"NEVER-LINE\"\n"
        "03.20 T \"NEVER-INNER\"");
    // The inner RETURN ends the inner group only; the outer group carries on after
    // its DO, and its own RETURN ends the outer one.
    TW_CHECK(contains(run.output, "OUTER"));
    TW_CHECK(contains(run.output, "INNER"));
    TW_CHECK(contains(run.output, "BACK"));
    TW_CHECK(contains(run.output, "DONE"));
    TW_CHECK(!contains(run.output, "NEVER"));
}

void test_focal_return_ends_a_for_body() {
    const FocalRun run = run_focal(
        "01.10 DO 2.10\n"
        "01.20 T \"AFTER\"\n"
        "01.30 Q\n"
        "02.10 FOR I=1,5;T I;RETURN\n"
        "02.20 T \"NEVER\"");
    // The loop stops on its first pass as well as the group: printing 1 then 2..5
    // would mean the RETURN only ended the group after the body had run to its end.
    TW_CHECK(contains(run.output, "1"));
    TW_CHECK(!contains(run.output, "2"));
    TW_CHECK(contains(run.output, "AFTER"));
    TW_CHECK(!contains(run.output, "NEVER"));
    TW_CHECK(!any_error(run.output));
}

void test_focal_return_without_a_group_is_reported() {
    const FocalRun run = run_focal("01.10 RETURN");
    TW_CHECK(any_error(run.output));
    TW_CHECK(contains(run.output, "RETURN without a DO group"));
}

void test_focal_do_runs_a_group_and_returns() {
    const FocalRun run = run_focal(
        "01.10 T \"START\"\n01.20 DO 2.10\n01.30 T \"END\"\n01.40 Q\n02.10 T \"GROUP\"");
    TW_CHECK(contains(run.output, "START"));
    TW_CHECK(contains(run.output, "GROUP"));
    TW_CHECK(contains(run.output, "END"));
}

void test_focal_do_nesting_is_bounded() {
    const FocalRun run = run_focal("01.10 DO 1.10");
    TW_CHECK(any_error(run.output));
    TW_CHECK(contains(run.output, "DO nested more than"));
}

void test_focal_labels_compare_as_numbers() {
    const FocalRun run = run_focal("01.10 GOTO 2.10\n02.10 T \"THERE\"");
    TW_CHECK(contains(run.output, "THERE"));
}

void test_focal_erase_all_forgets_variables() {
    const FocalRun run = run_focal("01.10 S A=1\n01.20 E ALL\n01.30 T A");
    TW_CHECK(contains(run.output, "0.00"));
}

void test_focal_quit_stops_the_program() {
    const FocalRun run = run_focal("01.10 T \"A\"\n01.20 Q\n01.30 T \"NEVER\"");
    TW_CHECK(contains(run.output, "A"));
    TW_CHECK(!contains(run.output, "NEVER"));
}

void test_focal_turtle_movement_is_silent() {
    const FocalRun run = run_focal("01.10 FOR I=1,4;FD 80;RT 90");
    TW_CHECK(run.output.empty());
    TW_CHECK_EQ(run.host.ops.size(), std::size_t{8});
}

void test_focal_turtle_argument_may_be_a_variable() {
    const FocalRun run = run_focal("01.10 S D=80\n01.20 FD D");
    TW_CHECK(!any_error(run.output));
    TW_CHECK_EQ(run.host.ops.front(), std::string{"forward 80"});
}

void test_focal_turtle_without_a_distance_is_an_error() {
    const FocalRun run = run_focal("01.10 FD");
    TW_CHECK(any_error(run.output));
    TW_CHECK(contains(run.output, "needs a distance"));
}

void test_focal_functions() {
    TW_CHECK(contains(run_focal("01.10 T FSQT(16)").output, "4.00"));
    TW_CHECK(contains(run_focal("01.10 T FPI").output, "3.14"));
    const FocalRun ran = run_focal("01.10 T FRAN");
    TW_CHECK(!any_error(ran.output));
    // FRAN is in [0, 1) and prints to two places, so a draw above 0.995 rounds
    // to "1.00" -- which is not an error, and not a reason for CI to fail once
    // in two hundred runs.
    TW_CHECK(contains(ran.output, "0.") || contains(ran.output, "1.00"));
    TW_CHECK(any_error(run_focal("01.10 T FPI(1)").output));
}

void test_focal_errors_are_reported() {
    TW_CHECK(contains(run_focal("01.10 TIPE X").output, "unknown command"));
    TW_CHECK(contains(run_focal("01.10 T HELLO").output, "quotes"));
    TW_CHECK(contains(run_focal("01.10 GOTO 9.9").output, "no line labelled"));
    TW_CHECK(contains(run_focal("01.10 T 1/0").output, "division by zero"));
    TW_CHECK(any_error(run_focal("01.10 T FSQT(-1)").output));
}

void test_focal_unassigned_single_letter_is_zero() {
    const FocalRun run = run_focal("01.10 T X");
    TW_CHECK(contains(run.output, "0.00"));
    TW_CHECK(!any_error(run.output));
}

void test_focal_ask_reads_the_answer() {
    const FocalRun run =
        run_focal("01.10 ASK \"How many? \" N\n01.20 T \"You said \",N", {"42"});
    TW_CHECK_EQ(run.prompts.size(), std::size_t{1});
    TW_CHECK_EQ(run.prompts[0], std::string{"How many? "});
    TW_CHECK(contains(run.output, "You said 42.00"));
    TW_CHECK(!any_error(run.output));
}

void test_focal_ask_accepts_a_comma_before_the_name() {
    const FocalRun spaced =
        run_focal("01.10 ASK \"How many? \" N\n01.20 T \"You said \",N", {"42"});
    const FocalRun comma =
        run_focal("01.10 ASK \"How many? \", N\n01.20 T \"You said \",N", {"42"});
    TW_CHECK(contains(comma.output, "You said 42.00"));
    TW_CHECK(comma.output == spaced.output);
}

// ---------------------------------------------------------------------------
// PILOT
// ---------------------------------------------------------------------------

void test_pilot_type_accepts_match() {
    const PilotRun run = run_pilot(
        "T: Q\nA:\nM: PARIS\nTY: Correct\nTN: Wrong", {"Paris"});
    TW_CHECK(contains(run.output, "Correct"));
    TW_CHECK(!contains(run.output, "Wrong"));
    TW_CHECK_EQ(run.prompts.size(), std::size_t{1});

    const PilotRun wrong = run_pilot(
        "T: Q\nA:\nM: PARIS\nTY: Correct\nTN: Wrong", {"Rome"});
    TW_CHECK(contains(wrong.output, "Wrong"));
    TW_CHECK(!contains(wrong.output, "Correct"));
}

void test_pilot_substring_and_wildcards_match() {
    const PilotRun substring = run_pilot(
        "A:\nM: PARIS\nTY: HIT\nTN: MISS", {"I like PARIS best"});
    TW_CHECK(contains(substring.output, "HIT"));

    const PilotRun wildcard = run_pilot("A:\nM: P*S\nTY: HIT\nTN: MISS", {"PARIS"});
    TW_CHECK(contains(wildcard.output, "HIT"));
}

// A lesson writes its alternatives one per line as often as comma-separated within
// one, and the two mean the same thing. Reading only the last unit made every
// lesson spelled the two-line way unwinnable: `number_game` could not be guessed
// correctly, because `M: 5` then `M: five` kept only `five`.
void test_pilot_consecutive_m_units_are_one_alternative_set() {
    const char* const lesson = "T: Q\nA:\nM: 5\nM: five\nTY: MATCHED\nTN: NOT";

    const PilotRun first = run_pilot(lesson, {"5"});
    TW_CHECK(contains(first.output, "MATCHED"));
    const PilotRun second = run_pilot(lesson, {"five"});
    TW_CHECK(contains(second.output, "MATCHED"));
    const PilotRun wrong = run_pilot(lesson, {"seven"});
    TW_CHECK(contains(wrong.output, "NOT"));
    TW_CHECK(!contains(wrong.output, "MATCHED"));

    // The wildcard in the first unit still matches when a later unit does not,
    // which is the reading that differs from "the last M: decides".
    const PilotRun wildcard_first = run_pilot(
        "T: Q\nA:\nM: *\nM: PARIS\nTY: MATCHED\nTN: NOT", {"ROME"});
    TW_CHECK(contains(wildcard_first.output, "MATCHED"));

    // A comma-separated line and a run of lines are the same set, so the group is
    // not read twice: `TY:` follows the run, not each unit of it.
    const PilotRun comma = run_pilot("T: Q\nA:\nM: 5, five\nTY: MATCHED\nTN: NOT", {"five"});
    TW_CHECK(contains(comma.output, "MATCHED"));

    // The match variables belong to the alternative that matched, wherever in the
    // run it was written.
    const PilotRun vars = run_pilot(
        "T: Q\nA:\nM: 5\nM: PARIS\nTY: [$MATCH]\nTN: NOT", {"I said PARIS"});
    TW_CHECK(contains(vars.output, "[PARIS]"));

    // A comma list and a run of lines are the same set, so they combine.
    const PilotRun mixed = run_pilot("T: Q\nA:\nM: 5, five\nM: V\nTY: MATCHED\nTN: NOT", {"V"});
    TW_CHECK(contains(mixed.output, "MATCHED"));

    // Anything that is not a match unit ends the set, so two `M:` units with a
    // `TY:` between them are two tests and not one alternative list.
    const PilotRun separate = run_pilot(
        "T: Q\nA:\nM: *\nTY: FIRST\nM: PARIS\nTN: SECOND");
    TW_CHECK(contains(separate.output, "FIRST"));
    TW_CHECK(contains(separate.output, "SECOND"));
}

void test_pilot_jumps_and_labels() {
    const PilotRun run = run_pilot("J: MARK\nT: NOT REACHED\nL: MARK\nT: LANDED");
    TW_CHECK(contains(run.output, "LANDED"));
    TW_CHECK(!contains(run.output, "NOT REACHED"));
}

void test_pilot_subroutines_return_at_e() {
    const PilotRun run = run_pilot("U: *SUB\nT: BACK\nE:\n*SUB\nT: INSIDE\nE:");
    TW_CHECK(contains(run.output, "INSIDE"));
    TW_CHECK(contains(run.output, "BACK"));
}

void test_pilot_compute_and_branch() {
    const PilotRun run =
        run_pilot("C:X = 5\nB:X=*HIT\nT: MISSED\nE:\n*HIT\nT: BRANCHED");
    TW_CHECK(contains(run.output, "BRANCHED"));
    TW_CHECK(!contains(run.output, "MISSED"));
}

void test_pilot_strings_and_computation() {
    const PilotRun run = run_pilot("C:$GREETING = Hello\nT: Said $GREETING");
    TW_CHECK(contains(run.output, "Said Hello"));

    const PilotRun computed = run_pilot("C:X = 2+3\nT: #X");
    TW_CHECK(contains(computed.output, "5"));
}

void test_pilot_no_and_hint() {
    const PilotRun run = run_pilot("N: NO MATCH\nT: DONE");
    TW_CHECK(contains(run.output, "NO MATCH"));

    const PilotRun hint = run_pilot("H: Try the other one");
    TW_CHECK(contains(hint.output, "💡 Hint: Try the other one"));
}

void test_pilot_graphics_and_text() {
    const PilotRun run = run_pilot(
        "G: FD 50\nG: RT 90\nG: FILL\nG: TEXT A label");
    TW_CHECK_EQ(run.host.ops.size(), std::size_t{3});
    TW_CHECK_EQ(run.host.ops.at(0), std::string{"forward 50"});
    TW_CHECK_EQ(run.host.ops.at(1), std::string{"right 90"});
    TW_CHECK_EQ(run.host.ops.at(2), std::string{"fill #FFFFFF"});
    TW_CHECK(contains(run.output, "📝 A label"));
}

void test_pilot_reports_errors() {
    TW_CHECK(contains(run_pilot("LINK").output, "LINK requires a lesson file"));
    TW_CHECK(contains(run_pilot("LINK missing.pilot").output, "cannot open 'missing.pilot'"));
    TW_CHECK(contains(run_pilot("J: NOWHERE").output, "Label 'NOWHERE' not found"));
    TW_CHECK(contains(run_pilot("F: OPEN notes.txt X").output, "mode R|W|A"));
}

// `LINK` reported lesson chaining as unimplemented, which made a lesson that
// hands over to a second lesson impossible. The file now replaces the one
// running and keeps its variables, and the lesson that linked does not carry on.
void test_pilot_link_chains_to_another_lesson() {
    namespace fs = std::filesystem;
    const fs::path root = fs::temp_directory_path() / "timewarp-pilot-link";
    std::error_code ignored;
    fs::remove_all(root, ignored);
    fs::create_directories(root, ignored);
    {
        std::ofstream second{root / "second.pilot"};
        second << "T: IN THE SECOND\nT: X IS #X\n";
    }

    const fs::path started_in = fs::current_path();
    std::error_code error;
    fs::current_path(root, error);
    TW_CHECK(!error);
    const PilotRun run = run_pilot("C:X = 7\nLINK second.pilot\nT: NOT REACHED");
    fs::current_path(started_in, ignored);
    fs::remove_all(root, ignored);

    TW_CHECK(!any_error(run.output));
    TW_CHECK(contains(run.output, "IN THE SECOND"));
    // The linked file sees what the first one computed.
    TW_CHECK(contains(run.output, "X IS 7"));
    TW_CHECK(!contains(run.output, "NOT REACHED"));
}

// A unit file command used to count its arguments strictly: `F: OPEN notes.txt`
// demanded a mode, and `F: WRITE notes.txt hello world` was three arguments
// where two were wanted, so the common spelling wrote nothing.
void test_pilot_file_open_defaults_to_reading_and_write_takes_the_line() {
    namespace fs = std::filesystem;
    const fs::path root = fs::temp_directory_path() / "timewarp-pilot-files";
    std::error_code ignored;
    fs::remove_all(root, ignored);
    fs::create_directories(root, ignored);

    const fs::path started_in = fs::current_path();
    std::error_code error;
    fs::current_path(root, error);
    TW_CHECK(!error);
    const PilotRun wrote = run_pilot(
        "C:X = 7\n"
        "F: OPEN notes.txt W\n"
        "F: WRITE notes.txt total #X words\n"
        "F: CLOSE notes.txt\n"
        "F: OPEN notes.txt\n"
        "F: READ notes.txt LINE$\n"
        "F: CLOSE notes.txt\n"
        "T: SAID $LINE");
    fs::current_path(started_in, ignored);
    fs::remove_all(root, ignored);

    TW_CHECK(!any_error(wrote.output));
    TW_CHECK(contains(wrote.output, "SAID total 7 words"));
}

// The IDE sets a run's directory before it starts, and a file statement resolves
// against it -- the same base BASIC uses. Without that, `F: OPEN notes.txt` in a
// lesson opened from a project looked in whatever directory the application was
// started from, and a lesson could not read the file beside it.
void test_pilot_files_resolve_against_the_runs_own_directory() {
    namespace fs = std::filesystem;
    const fs::path root = fs::temp_directory_path() / "timewarp-pilot-base";
    const fs::path base = root / "base";
    const fs::path elsewhere = root / "elsewhere";
    std::error_code ignored;
    fs::remove_all(root, ignored);
    fs::create_directories(base, ignored);
    fs::create_directories(elsewhere, ignored);
    {
        std::ofstream notes{base / "notes.txt"};
        notes << "beside the lesson\n";
    }
    {
        std::ofstream next{base / "next.pilot"};
        next << "T: THE SECOND LESSON\n";
    }
    {
        std::ofstream outside{root / "outside.txt"};
        outside << "not for this lesson\n";
    }

    const fs::path started_in = fs::current_path();
    std::error_code error;
    fs::current_path(elsewhere, error);
    TW_CHECK(!error);
    const PilotRun read = run_pilot(
        "F: OPEN notes.txt\n"
        "F: READ notes.txt LINE$\n"
        "F: CLOSE notes.txt\n"
        "T: SAID $LINE",
        {""}, base.string());
    const PilotRun linked = run_pilot("LINK next.pilot", {""}, base.string());
    const PilotRun escaped = run_pilot("F: OPEN ../outside.txt", {""}, base.string());
    fs::current_path(started_in, ignored);
    fs::remove_all(root, ignored);

    TW_CHECK(!any_error(read.output));
    TW_CHECK(contains(read.output, "SAID beside the lesson"));
    TW_CHECK(contains(linked.output, "THE SECOND LESSON"));
    // A name that would leave the directory is refused before it is opened.
    TW_CHECK(contains(escaped.output, "Path traversal not allowed"));
}

// ---------------------------------------------------------------------------
// COMAL
// ---------------------------------------------------------------------------

struct ComalRun {
    std::vector<std::string> output;
    RecordingHost host;
};

ComalRun run_comal(std::string_view source) {
    ComalRun run;
    Interpreter interpreter{Language::Comal, run.host};
    interpreter.set_input_callback([](const std::string&) { return std::string{}; });
    interpreter.load_program(source);
    interpreter.run();
    run.output = interpreter.output();
    return run;
}

void test_comal_print_and_assignment() {
    const ComalRun run = run_comal("10 X := 2 + 3\n20 PRINT X");
    TW_CHECK(contains(run.output, "5"));
    const ComalRun strings = run_comal("10 A$ := \"hi\"\n20 PRINT A$");
    TW_CHECK(contains(strings.output, "hi"));
}

void test_comal_if_blocks() {
    const ComalRun run = run_comal(
        "10 X := 2\n"
        "20 IF X = 1 THEN\n"
        "30 PRINT \"ONE\"\n"
        "40 ELIF X = 2 THEN\n"
        "50 PRINT \"TWO\"\n"
        "60 ELSE\n"
        "70 PRINT \"OTHER\"\n"
        "80 ENDIF\n");
    TW_CHECK(contains(run.output, "TWO"));
    TW_CHECK(!contains(run.output, "ONE"));

    const ComalRun single = run_comal("10 IF 1 = 1 THEN PRINT \"YES\"");
    TW_CHECK(contains(single.output, "YES"));
}

void test_comal_loops() {
    const ComalRun for_loop = run_comal("10 FOR I := 1 TO 3\n20 PRINT I\n30 NEXT I");
    TW_CHECK(contains(for_loop.output, "1"));
    TW_CHECK(contains(for_loop.output, "3"));

    const ComalRun while_loop =
        run_comal("10 I := 0\n20 WHILE I < 2\n30 I := I + 1\n40 PRINT I\n50 ENDWHILE");
    TW_CHECK(contains(while_loop.output, "2"));

    const ComalRun repeat =
        run_comal("10 I := 0\n20 REPEAT\n30 I := I + 1\n40 UNTIL I = 2\n50 PRINT I");
    TW_CHECK(contains(repeat.output, "2"));

    const ComalRun loop = run_comal(
        "10 I := 0\n20 LOOP\n30 I := I + 1\n40 IF I = 2 THEN EXIT\n50 ENDLOOP\n60 PRINT I");
    TW_CHECK(contains(loop.output, "2"));
}

void test_comal_procedures() {
    const ComalRun run = run_comal(
        "10 CALL DOUBLE(3)\n20 PRINT RESULT\n30 END\n"
        "40 PROC DOUBLE(N)\n50 RESULT := N * 2\n60 ENDPROC");
    TW_CHECK(contains(run.output, "6"));
}

void test_comal_arrays_and_data() {
    const ComalRun array =
        run_comal("10 DIM A(3)\n20 A(2) := 9\n30 PRINT A(2)");
    TW_CHECK(contains(array.output, "9"));

    const ComalRun data =
        run_comal("10 DATA 4, 5\n20 READ X, Y\n30 PRINT X + Y");
    TW_CHECK(contains(data.output, "9"));
}

// A FUNC could do nothing with a variable of its own: every name it touched was the
// caller's. LOCAL gives it one, and gives the caller theirs back on the way out --
// including when the body throws.

void test_comal_function_local_keeps_the_callers_variable() {
    const ComalRun run = run_comal(
        "10 T = 99\n"
        "20 PRINT DOUBLE(21)\n"
        "30 PRINT T\n"
        "40 END\n"
        "100 FUNC DOUBLE(N)\n"
        "110 LOCAL T\n"
        "120 T = N * 2\n"
        "130 RETURN T\n"
        "140 ENDFUNC");
    TW_CHECK(contains(run.output, "42"));
    // The caller's T is 99 again: the function's T was its own.
    TW_CHECK(contains(run.output, "99"));
    TW_CHECK(!any_error(run.output));
}

void test_comal_function_local_is_not_leaked_to_the_caller() {
    // With no T of the caller's, the local one is gone after the call rather than
    // left behind at its last value.
    const ComalRun run = run_comal(
        "10 PRINT DOUBLE(4)\n"
        "20 PRINT T\n"
        "30 END\n"
        "100 FUNC DOUBLE(N)\n"
        "110 LOCAL T\n"
        "120 T = N * 2\n"
        "130 RETURN T\n"
        "140 ENDFUNC");
    TW_CHECK(contains(run.output, "8"));
    TW_CHECK(contains(run.output, "0"));
}

// A FUNC body is statements, so a body that chooses or repeats has to run as one:
// the caller is inside an expression, and an expression cannot hand control back to
// the run loop. These three are what that means -- a branch, a loop and a call to
// another function from inside a body.

void test_comal_function_body_branches() {
    const ComalRun run = run_comal(
        "10 PRINT KIND(2)\n"
        "20 END\n"
        "100 FUNC KIND(N)\n"
        "110 IF N = 1 THEN RETURN 10\n"
        "120 IF N = 2 THEN RETURN 20\n"
        "130 RETURN 0\n"
        "140 ENDFUNC");
    TW_CHECK(contains(run.output, "20"));
    TW_CHECK(!any_error(run.output));
}

void test_comal_function_body_loops() {
    const ComalRun run = run_comal(
        "10 PRINT TOTAL(4)\n"
        "20 END\n"
        "100 FUNC TOTAL(N)\n"
        "110 LOCAL SUM\n"
        "120 SUM = 0\n"
        "130 FOR I := 1 TO N\n"
        "140 SUM = SUM + I\n"
        "150 NEXT I\n"
        "160 RETURN SUM\n"
        "170 ENDFUNC");
    TW_CHECK(contains(run.output, "10"));
    TW_CHECK(!any_error(run.output));
}

void test_comal_function_body_calls_another_function() {
    const ComalRun run = run_comal(
        "10 PRINT OUTER(3)\n"
        "20 END\n"
        "100 FUNC OUTER(N)\n"
        "110 RETURN INNER(N) + 1\n"
        "120 ENDFUNC\n"
        "130 FUNC INNER(N)\n"
        "140 RETURN N * 10\n"
        "150 ENDFUNC");
    TW_CHECK(contains(run.output, "31"));
    TW_CHECK(!any_error(run.output));
}

void test_comal_turtle() {
    const ComalRun run = run_comal("10 MOVE 50\n20 TURN 90\n30 PLOT");
    TW_CHECK_EQ(run.host.ops.size(), std::size_t{3});
    TW_CHECK_EQ(run.host.ops.at(0), std::string{"forward 50"});
    TW_CHECK_EQ(run.host.ops.at(1), std::string{"right 90"});
    TW_CHECK(run.host.ops.at(2).rfind("point 0 0 #", 0) == 0);
}

// ---------------------------------------------------------------------------
// The debugger's call chain
// ---------------------------------------------------------------------------

// A pause in a line-by-line language used to name the line and nothing else: the
// return stack each of these languages keeps is a list of line indices, and
// nothing published it. The statements mirror their frames on the interpreter at
// the same points they push and pop, so the chain reaches the Debug panel and
// `debug.*` -- outermost first, waiting frames at their call sites and the
// innermost at the line it is standing on.
std::vector<timewarp::lang::CallFrame> frames_at(Language language,
                                                 std::string_view source,
                                                 std::size_t index) {
    RecordingHost host;
    Interpreter interpreter{language, host};
    timewarp::lang::DebugSession session;
    session.set_breakpoints({index});
    std::vector<timewarp::lang::CallFrame> frames;
    session.on_paused = [&](int) {
        frames = interpreter.call_stack();
        session.request_continue();
    };
    interpreter.set_debug_session(&session);
    interpreter.load_program(source);
    interpreter.run();
    // The chain describes a run, so nothing is left to answer with afterwards.
    TW_CHECK(interpreter.call_stack().empty());
    return frames;
}

void test_focal_group_reports_a_frame() {
    std::printf("-- debug: focal call chain\n");
    const std::vector<timewarp::lang::CallFrame> frames = frames_at(
        Language::Focal,
        "1.1 T \"START\"\n"
        "1.2 D 2.1\n"
        "1.3 Q\n"
        "2.1 T \"IN\"\n"
        "2.2 R\n",
        3);  // `T "IN"`, which only runs inside the group the line above calls
    TW_CHECK_EQ(frames.size(), std::size_t{2});
    if (frames.size() == 2) {
        TW_CHECK_EQ(frames.at(0).procedure, std::string{"PROGRAM"});
        TW_CHECK_EQ(frames.at(0).line, 2);
        // A FOCAL group has no name of its own, so the frame is the group it ran,
        // and its line is the statement inside it rather than the DO that called it.
        TW_CHECK_EQ(frames.at(1).procedure, std::string{"DO 2.1"});
        TW_CHECK_EQ(frames.at(1).line, 4);
    }
}

void test_pilot_unit_reports_a_frame() {
    std::printf("-- debug: pilot call chain\n");
    const std::vector<timewarp::lang::CallFrame> frames = frames_at(
        Language::Pilot,
        "T:Start\n"
        "U:*SUB\n"
        "T:After\n"
        "E:\n"
        "*SUB\n"
        "T:Inside\n"
        "E:\n",
        5);  // `T:Inside`, reached through the `U:` above it
    TW_CHECK_EQ(frames.size(), std::size_t{2});
    if (frames.size() == 2) {
        TW_CHECK_EQ(frames.at(0).procedure, std::string{"PROGRAM"});
        TW_CHECK_EQ(frames.at(0).line, 2);
        // A unit is named by its label, which is what the program calls it.
        TW_CHECK_EQ(frames.at(1).procedure, std::string{"*SUB"});
        TW_CHECK_EQ(frames.at(1).line, 6);
    }
}

void test_comal_procedure_reports_a_frame() {
    std::printf("-- debug: comal call chain\n");
    const std::vector<timewarp::lang::CallFrame> frames = frames_at(
        Language::Comal,
        "10 CALL SHOUT\n"
        "20 END\n"
        "30 PROC SHOUT\n"
        "40 PRINT \"IN\"\n"
        "50 ENDPROC\n",
        3);  // the PRINT inside SHOUT
    TW_CHECK_EQ(frames.size(), std::size_t{2});
    if (frames.size() == 2) {
        TW_CHECK_EQ(frames.at(0).procedure, std::string{"PROGRAM"});
        TW_CHECK_EQ(frames.at(0).line, 10);
        TW_CHECK_EQ(frames.at(1).procedure, std::string{"SHOUT"});
        TW_CHECK_EQ(frames.at(1).line, 40);
    }
}

}  // namespace tw::lang_tests
