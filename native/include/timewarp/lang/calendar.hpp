// SPDX-License-Identifier: AGPL-3.0-only
//
// The civil calendar, as a date means it here.
//
// `DATE$` reads the host's clock, and the planner's recurrences will need the
// same questions answered: what the thirty-first of one month is in the next,
// which weekday a date falls on, how many days a month has. Those answers are
// arithmetic on the proleptic Gregorian calendar, and they are kept here rather
// than left to `mktime`, whose answer depends on the time zone the machine
// happens to be in -- a monthly reminder must not move because a user travels,
// and a test must not change its answer at midnight.
//
// The rule that matters is month arithmetic: `add_months` clamps to the end of
// the month, so 31 January plus one month is 28 February, or the 29th in a leap
// year. The clamp happens once, at the answer. Adding a month twice from 31
// January gives 28 March, not 31 March: the second step is given a February
// date and cannot know that three days were lost on the way.

#pragma once

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>

namespace timewarp::lang::calendar {

/// A date in the proleptic Gregorian calendar. Months and days are one-based,
/// because that is how the languages and the user write them.
struct Date {
    int year = 1970;
    int month = 1;
    int day = 1;

    friend bool operator==(const Date&, const Date&) = default;
};

/// The Gregorian rule: divisible by four, except centuries not divisible by
/// four hundred.
[[nodiscard]] bool is_leap_year(int year) noexcept;

/// Days in `month` of `year`, or 0 when `month` is outside 1-12.
[[nodiscard]] int days_in_month(int year, int month) noexcept;

/// Days since 1970-01-01; negative before it. The arithmetic every other
/// function here is built on.
[[nodiscard]] std::int64_t serial(const Date& date) noexcept;

/// The date `days` after `date`; a negative count goes backwards.
[[nodiscard]] Date add_days(const Date& date, std::int64_t days) noexcept;

/// The date `months` after `date`, clamped to the last day of the month it
/// lands in. A negative count goes backwards.
[[nodiscard]] Date add_months(const Date& date, std::int64_t months) noexcept;

/// Sunday is 0 through Saturday 6, which is what both C and the reference use.
[[nodiscard]] int weekday(const Date& date) noexcept;

/// The first date on or after `date` that falls on `target` (0 = Sunday). A
/// date already on that weekday is its own answer, so a weekly recurrence due
/// today is due today rather than in seven days.
[[nodiscard]] Date on_or_after_weekday(const Date& date, int target) noexcept;

/// A strict `YYYY-MM-DD` date. Anything else is `nullopt`, including a day that
/// does not exist in its month: 29 February in a common year is a mistake to
/// report, not a date to adjust.
[[nodiscard]] std::optional<Date> parse_iso_date(std::string_view text) noexcept;

[[nodiscard]] std::string format_iso_date(const Date& date);
/// `MM-DD-YYYY`, the ten characters `DATE$` returns and the reference printed.
[[nodiscard]] std::string format_us_date(const Date& date);
/// `Wednesday, 15 March 2025`, for a message a person reads.
[[nodiscard]] std::string format_human_date(const Date& date);

/// `January` through `December`, or an empty view for an invalid month.
[[nodiscard]] std::string_view month_name(int month) noexcept;
/// `Sunday` through `Saturday`, or an empty view for an invalid weekday.
[[nodiscard]] std::string_view weekday_name(int day) noexcept;

/// The host's local date. The one function here that reads the clock, kept
/// apart so every other function is a pure function of its arguments.
[[nodiscard]] Date today_local();

}  // namespace timewarp::lang::calendar
