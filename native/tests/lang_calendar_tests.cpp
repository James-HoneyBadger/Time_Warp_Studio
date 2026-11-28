// SPDX-License-Identifier: AGPL-3.0-only
//
// The civil calendar: month lengths, month arithmetic, weekdays and the two
// date formats.
//
// The month-end cases are the regression this suite exists for. A monthly
// reminder on the thirty-first that answered "3 March" for February, or that
// quietly kept a clamped day for the rest of the year, would be wrong in a way
// nobody notices until the next month.

#include "lang/support.hpp"

#include "timewarp/lang/calendar.hpp"

namespace tw::lang_tests {

namespace {

using timewarp::lang::calendar::Date;

Date on(int year, int month, int day) { return Date{year, month, day}; }

}  // namespace

void test_calendar_leap_years_follow_the_gregorian_rule() {
    using timewarp::lang::calendar::is_leap_year;

    TW_CHECK(is_leap_year(2024));
    TW_CHECK(is_leap_year(2000));
    TW_CHECK(!is_leap_year(2023));
    TW_CHECK(!is_leap_year(1900));
    TW_CHECK(!is_leap_year(2100));
}

void test_calendar_month_lengths_include_the_leap_day() {
    using timewarp::lang::calendar::days_in_month;

    TW_CHECK_EQ(days_in_month(2023, 2), 28);
    TW_CHECK_EQ(days_in_month(2024, 2), 29);
    TW_CHECK_EQ(days_in_month(1900, 2), 28);
    TW_CHECK_EQ(days_in_month(2000, 2), 29);
    TW_CHECK_EQ(days_in_month(2025, 4), 30);
    TW_CHECK_EQ(days_in_month(2025, 12), 31);
    // A month outside the calendar is not a month with a length.
    TW_CHECK_EQ(days_in_month(2025, 0), 0);
    TW_CHECK_EQ(days_in_month(2025, 13), 0);
}

void test_calendar_month_arithmetic_clamps_to_the_last_day() {
    using timewarp::lang::calendar::add_months;

    TW_CHECK_EQ(add_months(on(2025, 1, 31), 1), on(2025, 2, 28));
    TW_CHECK_EQ(add_months(on(2024, 1, 31), 1), on(2024, 2, 29));
    TW_CHECK_EQ(add_months(on(2023, 1, 31), 1), on(2023, 2, 28));
    TW_CHECK_EQ(add_months(on(2025, 3, 31), 1), on(2025, 4, 30));
    TW_CHECK_EQ(add_months(on(2025, 8, 31), 1), on(2025, 9, 30));
    // The clamp is per call, not remembered: a year of monthly steps from 31
    // January lands on 31 January, because each step is given the date it was
    // asked about.
    TW_CHECK_EQ(add_months(on(2025, 1, 31), 12), on(2026, 1, 31));

    // A clamp and a later step: January to February loses the 31st, and
    // February to March cannot restore it.
    const Date clamped = add_months(on(2025, 1, 31), 1);
    TW_CHECK_EQ(add_months(clamped, 1), on(2025, 3, 28));
}

void test_calendar_month_arithmetic_keeps_a_day_that_exists() {
    using timewarp::lang::calendar::add_months;

    TW_CHECK_EQ(add_months(on(2025, 1, 15), 1), on(2025, 2, 15));
    TW_CHECK_EQ(add_months(on(2024, 12, 15), 1), on(2025, 1, 15));
    TW_CHECK_EQ(add_months(on(2025, 1, 31), 0), on(2025, 1, 31));
    TW_CHECK_EQ(add_months(on(2025, 2, 28), 1), on(2025, 3, 28));
}

void test_calendar_month_arithmetic_crosses_years_both_ways() {
    using timewarp::lang::calendar::add_months;

    TW_CHECK_EQ(add_months(on(2025, 1, 31), 13), on(2026, 2, 28));
    TW_CHECK_EQ(add_months(on(2024, 12, 31), 2), on(2025, 2, 28));
    TW_CHECK_EQ(add_months(on(2025, 1, 15), -1), on(2024, 12, 15));
    TW_CHECK_EQ(add_months(on(2025, 3, 31), -1), on(2025, 2, 28));
    TW_CHECK_EQ(add_months(on(2024, 3, 31), -1), on(2024, 2, 29));
    TW_CHECK_EQ(add_months(on(2025, 1, 31), -13), on(2023, 12, 31));
}

void test_calendar_day_arithmetic_crosses_month_and_year_ends() {
    using timewarp::lang::calendar::add_days;
    using timewarp::lang::calendar::serial;

    TW_CHECK_EQ(add_days(on(2024, 2, 28), 1), on(2024, 2, 29));
    TW_CHECK_EQ(add_days(on(2024, 2, 29), 1), on(2024, 3, 1));
    TW_CHECK_EQ(add_days(on(2023, 2, 28), 1), on(2023, 3, 1));
    TW_CHECK_EQ(add_days(on(2025, 12, 31), 1), on(2026, 1, 1));
    TW_CHECK_EQ(add_days(on(2025, 1, 1), -1), on(2024, 12, 31));
    TW_CHECK_EQ(add_days(on(1970, 1, 1), -1), on(1969, 12, 31));
    TW_CHECK_EQ(add_days(on(2025, 3, 1), 365), on(2026, 3, 1));

    // Every day from 1999 to 2030 survives the round trip through the day
    // count, which is the only arithmetic every other function relies on.
    Date day = on(1999, 12, 31);
    bool round_trips = true;
    for (int step = 0; step < 30 * 366; ++step) {
        const Date next = add_days(day, 1);
        if (serial(next) - serial(day) != 1 || add_days(next, -1) != day) {
            round_trips = false;
            break;
        }
        day = next;
    }
    TW_CHECK(round_trips);
}

void test_calendar_weekday_names_the_right_day() {
    using timewarp::lang::calendar::weekday;

    TW_CHECK_EQ(weekday(on(1970, 1, 1)), 4);   // Thursday
    TW_CHECK_EQ(weekday(on(1969, 12, 31)), 3);  // Wednesday
    TW_CHECK_EQ(weekday(on(2000, 1, 1)), 6);   // Saturday
    TW_CHECK_EQ(weekday(on(2024, 2, 29)), 4);  // Thursday
    TW_CHECK_EQ(weekday(on(2025, 3, 15)), 6);  // Saturday
    TW_CHECK_EQ(weekday(on(1899, 12, 31)), 0); // Sunday
}

void test_calendar_next_weekday_is_on_or_after_the_date() {
    using timewarp::lang::calendar::on_or_after_weekday;

    // 2025-01-06 was a Monday.
    TW_CHECK_EQ(on_or_after_weekday(on(2025, 1, 6), 1), on(2025, 1, 6));
    TW_CHECK_EQ(on_or_after_weekday(on(2025, 1, 6), 2), on(2025, 1, 7));
    TW_CHECK_EQ(on_or_after_weekday(on(2025, 1, 6), 0), on(2025, 1, 12));
    // Across a month end, and from a leap day.
    TW_CHECK_EQ(on_or_after_weekday(on(2025, 1, 29), 1), on(2025, 2, 3));
    TW_CHECK_EQ(on_or_after_weekday(on(2024, 2, 29), 4), on(2024, 2, 29));
    // A weekday that is not a weekday is not a question worth failing over.
    TW_CHECK_EQ(on_or_after_weekday(on(2025, 1, 6), 7), on(2025, 1, 6));
}

void test_calendar_iso_dates_round_trip_and_reject_impossible_ones() {
    using timewarp::lang::calendar::format_iso_date;
    using timewarp::lang::calendar::parse_iso_date;

    for (const Date& date :
         {on(1970, 1, 1), on(1999, 12, 31), on(2000, 2, 29), on(2024, 2, 29),
          on(2025, 3, 15), on(2100, 12, 31)}) {
        const std::optional<Date> parsed = parse_iso_date(format_iso_date(date));
        TW_CHECK(parsed.has_value());
        TW_CHECK_EQ(parsed.value_or(Date{}), date);
    }

    // The day a month does not have is an error, not a date to adjust.
    TW_CHECK(!parse_iso_date("2023-02-29").has_value());
    TW_CHECK(!parse_iso_date("2025-04-31").has_value());
    TW_CHECK(!parse_iso_date("2025-13-01").has_value());
    TW_CHECK(!parse_iso_date("2025-00-10").has_value());
    TW_CHECK(!parse_iso_date("2025-01-00").has_value());
    // Only the one shape is a date here.
    TW_CHECK(!parse_iso_date("2025-1-01").has_value());
    TW_CHECK(!parse_iso_date("2025/01/01").has_value());
    TW_CHECK(!parse_iso_date("15-03-2025").has_value());
    TW_CHECK(!parse_iso_date("").has_value());
}

void test_calendar_formats_the_two_shapes_the_product_shows() {
    using timewarp::lang::calendar::format_human_date;
    using timewarp::lang::calendar::format_us_date;
    using timewarp::lang::calendar::month_name;
    using timewarp::lang::calendar::weekday_name;

    TW_CHECK_EQ(format_us_date(on(2025, 3, 5)), std::string{"03-05-2025"});
    TW_CHECK_EQ(format_us_date(on(2024, 12, 31)), std::string{"12-31-2024"});
    TW_CHECK_EQ(format_human_date(on(2025, 3, 15)),
                std::string{"Saturday, 15 March 2025"});
    TW_CHECK_EQ(format_human_date(on(2024, 2, 29)),
                std::string{"Thursday, 29 February 2024"});
    TW_CHECK_EQ(std::string{month_name(1)}, std::string{"January"});
    TW_CHECK_EQ(std::string{month_name(12)}, std::string{"December"});
    TW_CHECK_EQ(std::string{weekday_name(0)}, std::string{"Sunday"});
    TW_CHECK_EQ(std::string{weekday_name(6)}, std::string{"Saturday"});
}

}  // namespace tw::lang_tests
