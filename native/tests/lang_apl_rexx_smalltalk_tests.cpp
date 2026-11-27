// SPDX-License-Identifier: AGPL-3.0-only
//
// APL, REXX and Smalltalk.

#include "lang/support.hpp"

#include <cctype>
#include <clocale>
#include <string>
#include <string_view>

namespace tw::lang_tests {

// ---------------------------------------------------------------------------
// APL
// ---------------------------------------------------------------------------

struct AplRun {
    std::vector<std::string> output;
    RecordingHost host;
};

AplRun run_apl(std::string_view source) {
    AplRun run;
    Interpreter interpreter{Language::Apl, run.host};
    interpreter.set_input_callback([](const std::string&) { return std::string{}; });
    interpreter.load_program(source);
    interpreter.run();
    run.output = interpreter.output();
    return run;
}

void test_apl_iota_and_reshape() {
    const AplRun run = run_apl("IOTA 5\n2 3 RHO IOTA 6\nRHO 2 3 RHO IOTA 6");
    TW_CHECK_EQ(run.output.at(0), std::string{"1 2 3 4 5"});
    // The interpreter's logger splits a multi-line result, so each row of the
    // table is an output entry of its own.
    TW_CHECK_EQ(run.output.at(1), std::string{"1 2 3"});
    TW_CHECK_EQ(run.output.at(2), std::string{"4 5 6"});
    TW_CHECK_EQ(run.output.at(3), std::string{"2 3"});
}

// The run's budget counts statements, so a single `⍳` or `⍴` that asks for more
// memory than the machine has would be built before the next statement was
// counted. The engine refuses the array instead of building it.
void test_apl_array_size_is_bounded() {
    const AplRun big = run_apl("IOTA 2000001");
    TW_CHECK(!big.output.empty());
    TW_CHECK(big.output.at(0).find("more than 2000000") != std::string::npos);

    const AplRun shape = run_apl("2000001 RHO 1");
    TW_CHECK(!shape.output.empty());
    TW_CHECK(shape.output.at(0).find("more than 2000000") != std::string::npos);

    const AplRun small = run_apl("IOTA 5");
    TW_CHECK_EQ(small.output.at(0), std::string{"1 2 3 4 5"});
}

// The glyphs are UTF-8, and the tokenizer reads bytes. In a UTF-8 locale the C
// library calls a lead byte such as 0xE2 a letter and 0xA0 -- the last byte of
// `≠` -- a space, so a byte-wise `std::isalpha` turned `⍳` into a broken name and
// `≠` into a glyph with a byte missing. The program read correctly only because
// `time_warp_check` happens to run in the C locale; the IDE and `time_warp_teach`
// do not. This runs the glyphs under a locale that classifies high bytes, when the
// host has one, and always under whatever locale the test started in.
void test_apl_glyphs_do_not_depend_on_the_locale() {
    const char* const saved = std::setlocale(LC_ALL, nullptr);
    const std::string restore = saved != nullptr ? saved : "C";

    bool hostile = false;
    for (const char* candidate : {"en_US.UTF-8", "en_US.utf8", "C.UTF-8", "C.utf8"}) {
        if (std::setlocale(LC_ALL, candidate) == nullptr) {
            continue;
        }
        if (std::isalpha(0xE2) != 0 || std::isspace(0xA0) != 0) {
            hostile = true;
            break;
        }
    }

    const AplRun iota = run_apl("+/⍳10");
    TW_CHECK_EQ(iota.output.at(0), std::string{"55"});
    const AplRun not_equal = run_apl("1 2 3 ≠ 2");
    TW_CHECK_EQ(not_equal.output.at(0), std::string{"1 0 1"});

    // Recorded rather than asserted: a host with no locale that classifies high
    // bytes cannot exercise the bug, and failing there would fail on a machine
    // that is not wrong.
    std::printf("-- apl glyphs under hostile locale: %s\n", hostile ? "yes" : "no");
    std::setlocale(LC_ALL, restore.c_str());
}

void test_apl_scalar_functions_are_pervasive() {
    const AplRun run = run_apl("1 2 3 + 10\n1 2 3 TIMES 2");
    TW_CHECK_EQ(run.output.at(0), std::string{"11 12 13"});
    TW_CHECK_EQ(run.output.at(1), std::string{"2 4 6"});
}

void test_apl_reduce_and_scan() {
    const AplRun run = run_apl("+REDUCE IOTA 5\n+SCAN IOTA 3");
    TW_CHECK_EQ(run.output.at(0), std::string{"15"});
    TW_CHECK_EQ(run.output.at(1), std::string{"1 3 6"});
}

void test_apl_assignment_is_silent() {
    const AplRun run = run_apl("A ← 2 3 RHO IOTA 6\nRHO A");
    TW_CHECK_EQ(run.output.size(), std::size_t{1});
    TW_CHECK_EQ(run.output.at(0), std::string{"2 3"});
}

void test_apl_defined_function_returns_a_value() {
    const AplRun run = run_apl("∇ R ← DOUBLE X\n  R ← X TIMES 2\n∇\nDOUBLE 21");
    TW_CHECK(contains(run.output, "✅ APL: DOUBLE defined"));
    TW_CHECK_EQ(run.output.back(), std::string{"42"});
}

void test_apl_length_error_is_reported() {
    const AplRun run = run_apl("1 2 + 4 5 6");
    TW_CHECK(contains(run.output, "length error: 2 and 3"));
}

void test_apl_turtle_words_draw_and_stay_silent() {
    const AplRun run = run_apl("FD 100\nRT 90\nFD 50");
    TW_CHECK_EQ(run.host.ops.at(0), std::string{"forward 100"});
    TW_CHECK_EQ(run.host.ops.at(1), std::string{"right 90"});
    TW_CHECK_EQ(run.host.ops.at(2), std::string{"forward 50"});
    TW_CHECK(run.output.empty());
}

void test_apl_turtle_state_is_readable() {
    const AplRun run = run_apl("FD 100\nTX\nTY\nTHETA");
    TW_CHECK_EQ(run.output.at(0), std::string{"0"});
    TW_CHECK_EQ(run.output.at(1), std::string{"100"});
    TW_CHECK_EQ(run.output.at(2), std::string{"0"});
}

// ---------------------------------------------------------------------------
// REXX
// ---------------------------------------------------------------------------

struct RexxRun {
    std::vector<std::string> output;
    RecordingHost host;
};

RexxRun run_rexx(std::string_view source, const std::vector<std::string>& input = {}) {
    RexxRun run;
    Interpreter interpreter{Language::Rexx, run.host};
    // A PULL reads one line per statement that asks, in the order the program is
    // written, and an exhausted queue reads as an empty line.
    auto lines = input;
    interpreter.set_input_callback([lines = std::move(lines)](
                                       const std::string&) mutable -> std::string {
        if (lines.empty()) {
            return {};
        }
        std::string line = lines.front();
        lines.erase(lines.begin());
        return line;
    });
    interpreter.load_program(source);
    interpreter.run();
    run.output = interpreter.output();
    return run;
}

void test_rexx_say_concatenates_abutting_terms() {
    const RexxRun run = run_rexx("SAY 'hello' 'world'");
    TW_CHECK_EQ(run.output.at(0), std::string{"helloworld"});
}

void test_rexx_arithmetic_and_comparison() {
    const RexxRun product = run_rexx("SAY 6 * 7");
    const RexxRun quotient = run_rexx("SAY 7 % 2");
    const RexxRun comparison = run_rexx("SAY 1 = 2");
    TW_CHECK_EQ(product.output.at(0), std::string{"42"});
    TW_CHECK_EQ(quotient.output.at(0), std::string{"3"});
    TW_CHECK_EQ(comparison.output.at(0), std::string{"0"});
}

void test_rexx_do_loop_counts() {
    const RexxRun run = run_rexx("DO i = 1 TO 3\n  SAY i\nEND");
    TW_CHECK_EQ(run.output.size(), std::size_t{3});
    TW_CHECK_EQ(run.output.at(0), std::string{"1"});
    TW_CHECK_EQ(run.output.at(2), std::string{"3"});
}

void test_rexx_if_block_skips_the_else() {
    const RexxRun run = run_rexx(
        "IF 1 = 1 THEN DO\n  SAY 'yes'\nEND\nELSE DO\n  SAY 'no'\nEND");
    TW_CHECK_EQ(run.output.size(), std::size_t{1});
    TW_CHECK_EQ(run.output.at(0), std::string{"yes"});
}

void test_rexx_builtins() {
    const RexxRun substr = run_rexx("SAY SUBSTR('abcdef', 2, 3)");
    const RexxRun space = run_rexx("SAY SPACE('a b c', 0)");
    TW_CHECK_EQ(substr.output.at(0), std::string{"bcd"});
    TW_CHECK_EQ(space.output.at(0), std::string{"abc"});
}

void test_rexx_subroutine_returns_through_result() {
    const RexxRun run =
        run_rexx("CALL double 21\nSAY RESULT\nEXIT\ndouble:\n  RETURN ARG(1) * 2");
    TW_CHECK_EQ(run.output.at(0), std::string{"42"});
}

// REXX splits a line into one word per target and gives the last target everything
// that is left. A second name used to be left unset, so `PULL verb rest` lost the
// sentence.
void test_rexx_parse_gives_the_last_target_the_rest() {
    const RexxRun parsed =
        run_rexx("line = 'red green blue sky'\nPARSE VAR line first rest\nSAY rest");
    TW_CHECK_EQ(parsed.output.back(), std::string{"green blue sky"});

    // Abutting terms concatenate without a space, which is REXX's rule: the target
    // values are `a`, `b` and the remainder `c d`.
    const RexxRun three =
        run_rexx("line = 'a b c d'\nPARSE VAR line one two tail\nSAY one two tail");
    TW_CHECK_EQ(three.output.back(), std::string{"abc d"});
}

void test_rexx_pull_fills_every_target() {
    const RexxRun run =
        run_rexx("PULL verb rest\nSAY 'verb= ' verb\nSAY 'rest= ' rest", {"ADD 2 3"});
    TW_CHECK_EQ(run.output.at(run.output.size() - 2), std::string{"verb= ADD"});
    TW_CHECK_EQ(run.output.back(), std::string{"rest= 2 3"});
}

void test_rexx_turtle_words_draw() {
    const RexxRun run = run_rexx("FD 50\nRT 90");
    TW_CHECK_EQ(run.host.ops.at(0), std::string{"forward 50"});
    TW_CHECK_EQ(run.host.ops.at(1), std::string{"right 90"});
}

// ---------------------------------------------------------------------------
// Smalltalk
// ---------------------------------------------------------------------------

struct SmalltalkRun {
    std::vector<std::string> output;
    RecordingHost host;
};

SmalltalkRun run_smalltalk(std::string_view source) {
    SmalltalkRun run;
    Interpreter interpreter{Language::Smalltalk, run.host};
    interpreter.set_input_callback([](const std::string&) { return std::string{}; });
    interpreter.load_program(source);
    interpreter.run();
    run.output = interpreter.output();
    return run;
}

void test_smalltalk_class_and_instance_variable() {
    const SmalltalkRun run = run_smalltalk(
        "Object subclass: #Counter\n  instanceVariableNames: 'count'\n\n"
        "Counter >> initialize\n  count := 0\n\n"
        "Counter >> bump\n  count := count + 1\n\n"
        "Counter >> value\n  ^count\n\n| c |\nc := Counter new.\nc bump.\nc bump.\nc value");
    TW_CHECK_EQ(run.output.back(), std::string{"2"});
}

void test_smalltalk_block_is_a_closure() {
    const SmalltalkRun run = run_smalltalk(
        "| total |\ntotal := 10.\n[:n | total := total + n] value: 5.\ntotal");
    TW_CHECK_EQ(run.output.back(), std::string{"15"});
}

void test_smalltalk_cascade_sends_to_the_original_receiver() {
    const SmalltalkRun run = run_smalltalk("Transcript show: 'a'; cr");
    TW_CHECK_EQ(run.output.at(0), std::string{"a"});
}

void test_smalltalk_inject_and_range() {
    const SmalltalkRun run = run_smalltalk(
        "| s |\ns := (1 to: 4) inject: 0 into: [:a :b | a + b].\ns");
    TW_CHECK_EQ(run.output.back(), std::string{"10"});
}

void test_smalltalk_non_local_return_leaves_the_block() {
    const SmalltalkRun run = run_smalltalk("| b |\nb := [:x | ^x * 2].\nb value: 21");
    TW_CHECK_EQ(run.output.back(), std::string{"42"});
}

void test_smalltalk_method_answers_its_last_expression() {
    const SmalltalkRun run = run_smalltalk(
        "Object subclass: #Thing\n  instanceVariableNames: ''\n\n"
        "Thing >> greet\n  ^'hi'\n\nThing new greet");
    TW_CHECK_EQ(run.output.back(), std::string{"'hi'"});
}

void test_smalltalk_turtle_messages_draw() {
    const SmalltalkRun run = run_smalltalk(
        "| t |\nt := Turtle new.\nt forward: 100.\nt right: 90");
    TW_CHECK(run.host.ops.size() >= 2);
    TW_CHECK_EQ(run.host.ops.at(0), std::string{"forward 100"});
    TW_CHECK_EQ(run.host.ops.at(1), std::string{"right 90"});
}

// The debugger's stack list is what says *where* a stopped Smalltalk program is,
// and a Smalltalk method keeps no frame chain to ask: a method body cannot see its
// caller's temporaries, so the `Frame` graph is lexical. The runtime records the
// sends instead, and the interpreter lends that chain to whoever paused.
//
// The line the pause names has to be the line the gutter shows. A chunk is parsed
// on its own, and its nodes used to be numbered from 1 inside the chunk -- which
// made a breakpoint set by clicking the gutter never match inside a method.
void test_smalltalk_pause_names_the_frames_it_is_inside() {
    std::printf("-- debug: smalltalk call stack\n");
    RecordingHost host;
    Interpreter interpreter{Language::Smalltalk, host};
    timewarp::lang::DebugSession session;
    session.set_breakpoints({7});  // line 8: `count := count + 1`, inside bump
    std::vector<timewarp::lang::CallFrame> frames;
    int pauses = 0;
    int paused_at = 0;
    session.on_paused = [&](int line) {
        ++pauses;
        paused_at = line;
        frames = interpreter.call_stack();
        session.request_continue();
    };
    interpreter.set_debug_session(&session);
    interpreter.load_program(
        "Object subclass: #Counter\n"
        "  instanceVariableNames: 'count'\n"
        "\n"
        "Counter >> initialize\n"
        "  count := 0\n"
        "\n"
        "Counter >> bump\n"
        "  count := count + 1\n"
        "  ^count\n"
        "\n"
        "| c |\n"
        "c := Counter new.\n"
        "c bump");
    interpreter.run();

    TW_CHECK_EQ(pauses, 1);
    TW_CHECK_EQ(paused_at, 8);
    TW_CHECK_EQ(frames.size(), std::size_t{2});
    if (frames.size() == 2) {
        // Outermost first, the same order the Scheme machine reports, so the panel
        // needs no second convention. A waiting frame's line is its call site, so
        // the chunk shows the `c bump` it is standing on rather than the line it
        // started at.
        TW_CHECK_EQ(frames.at(0).procedure, std::string{"DoIt"});
        TW_CHECK_EQ(frames.at(0).line, 13);
        TW_CHECK_EQ(frames.at(1).procedure, std::string{"Counter>>bump"});
        TW_CHECK_EQ(frames.at(1).line, 8);
    }
    // The chain describes a run, not a machine: once the run is over the probe is
    // gone, so nothing can answer with frames whose objects were freed.
    TW_CHECK(interpreter.call_stack().empty());
}

// A REXX `CALL` pushes a return line and pops it at `RETURN`, and until now that
// stack was invisible: a learner stopped inside an internal routine saw the line
// and nothing about who called it. The statement mirrors the frame on the
// interpreter, so a pause reports the chain -- the program's own frame waiting at
// the `CALL`, then the routine at the line it is standing on.
void test_rexx_call_reports_a_frame() {
    std::printf("-- debug: rexx call chain\n");
    RecordingHost host;
    Interpreter interpreter{Language::Rexx, host};
    timewarp::lang::DebugSession session;
    session.set_breakpoints({5});  // `say 'hi'`, inside GREET
    std::vector<timewarp::lang::CallFrame> frames;
    int paused_at = 0;
    session.on_paused = [&](int line) {
        paused_at = line;
        frames = interpreter.call_stack();
        session.request_continue();
    };
    interpreter.set_debug_session(&session);
    interpreter.load_program(
        "say 'start'\n"
        "call greet\n"
        "say 'done'\n"
        "exit\n"
        "greet:\n"
        "  say 'hi'\n"
        "  return\n");
    interpreter.run();

    TW_CHECK_EQ(paused_at, 6);
    TW_CHECK_EQ(frames.size(), std::size_t{2});
    if (frames.size() == 2) {
        TW_CHECK_EQ(frames.at(0).procedure, std::string{"PROGRAM"});
        TW_CHECK_EQ(frames.at(0).line, 2);
        // The label is the routine's name, spelled the way the program spells it.
        TW_CHECK_EQ(frames.at(1).procedure, std::string{"GREET"});
        TW_CHECK_EQ(frames.at(1).line, 6);
    }
    TW_CHECK(interpreter.call_stack().empty());
}

}  // namespace tw::lang_tests
