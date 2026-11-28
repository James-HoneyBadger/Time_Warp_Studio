// SPDX-License-Identifier: AGPL-3.0-only

#include "timewarp/lang/calendar.hpp"

#include <cstdio>
#include <ctime>

namespace timewarp::lang::calendar {
namespace {

// Days between 0000-03-01 and 1970-01-01 in the proleptic Gregorian calendar.
// The civil algorithms below count from March so that a leap day is the last day
// of the year rather than a special case in the middle of it.
constexpr std::int64_t kEpochShift = 719468;

/// `YYYY-MM-DD` digit positions. Any non-digit answers -1 so the caller can
/// reject the whole string with one test.
int digits(std::string_view text, std::size_t at, std::size_t count) noexcept {
    int value = 0;
    for (std::size_t index = 0; index < count; ++index) {
        const char character = text[at + index];
        if (character < '0' || character > '9') {
            return -1;
        }
        value = value * 10 + (character - '0');
    }
    return value;
}

/// The date `days` after 1970-01-01, the inverse of `serial`.
Date from_serial(std::int64_t days) noexcept {
    days += kEpochShift;
    const std::int64_t era = (days >= 0 ? days : days - 146096) / 146097;
    const std::int64_t day_of_era = days - era * 146097;
    const std::int64_t year_of_era =
        (day_of_era - day_of_era / 1460 + day_of_era / 36524 -
         day_of_era / 146096) /
        365;
    const std::int64_t day_of_year =
        day_of_era - (365 * year_of_era + year_of_era / 4 - year_of_era / 100);
    const std::int64_t month_position = (5 * day_of_year + 2) / 153;
    const int day = static_cast<int>(day_of_year - (153 * month_position + 2) / 5 + 1);
    const int month =
        static_cast<int>(month_position + (month_position < 10 ? 3 : -9));
    const std::int64_t year = year_of_era + era * 400 + (month <= 2 ? 1 : 0);
    return Date{static_cast<int>(year), month, day};
}

constexpr const char* kMonthNames[] = {"January",   "February", "March",    "April",
                                       "May",       "June",     "July",     "August",
                                       "September", "October",  "November", "December"};

constexpr const char* kWeekdayNames[] = {"Sunday",   "Monday", "Tuesday",  "Wednesday",
                                         "Thursday", "Friday", "Saturday"};

}  // namespace

bool is_leap_year(int year) noexcept {
    return year % 4 == 0 && (year % 100 != 0 || year % 400 == 0);
}

int days_in_month(int year, int month) noexcept {
    if (month < 1 || month > 12) {
        return 0;
    }
    if (month == 2) {
        return is_leap_year(year) ? 29 : 28;
    }
    return month == 4 || month == 6 || month == 9 || month == 11 ? 30 : 31;
}

std::int64_t serial(const Date& date) noexcept {
    const std::int64_t year = static_cast<std::int64_t>(date.year) - (date.month <= 2 ? 1 : 0);
    const std::int64_t era = (year >= 0 ? year : year - 399) / 400;
    const std::int64_t year_of_era = year - era * 400;
    const std::int64_t month_position = date.month > 2 ? date.month - 3 : date.month + 9;
    const std::int64_t day_of_year = (153 * month_position + 2) / 5 + date.day - 1;
    const std::int64_t day_of_era =
        year_of_era * 365 + year_of_era / 4 - year_of_era / 100 + day_of_year;
    return era * 146097 + day_of_era - kEpochShift;
}

Date add_days(const Date& date, std::int64_t days) noexcept {
    return from_serial(serial(date) + days);
}

Date add_months(const Date& date, std::int64_t months) noexcept {
    const std::int64_t index =
        static_cast<std::int64_t>(date.year) * 12 + (date.month - 1) + months;
    // Floor division: a negative count from January must land in the previous
    // year, and truncation toward zero would leave it in December of this one.
    std::int64_t year = index / 12;
    std::int64_t month = index % 12;
    if (month < 0) {
        month += 12;
        year -= 1;
    }
    const int month_number = static_cast<int>(month) + 1;
    const int last_day = days_in_month(static_cast<int>(year), month_number);
    return Date{static_cast<int>(year), month_number, date.day < last_day ? date.day : last_day};
}

int weekday(const Date& date) noexcept {
    // 1970-01-01 was a Thursday, which is 4 in the Sunday-first convention.
    const std::int64_t days = serial(date);
    return static_cast<int>(((days + 4) % 7 + 7) % 7);
}

Date on_or_after_weekday(const Date& date, int target) noexcept {
    if (target < 0 || target > 6) {
        return date;
    }
    return add_days(date, (target - weekday(date) + 7) % 7);
}

std::optional<Date> parse_iso_date(std::string_view text) noexcept {
    if (text.size() != 10 || text[4] != '-' || text[7] != '-') {
        return std::nullopt;
    }
    const int century = digits(text, 0, 2);
    const int rest_of_year = digits(text, 2, 2);
    const int month = digits(text, 5, 2);
    const int day = digits(text, 8, 2);
    if (century < 0 || rest_of_year < 0 || month < 0 || day < 0) {
        return std::nullopt;
    }
    const int year = century * 100 + rest_of_year;
    if (month < 1 || month > 12 || day < 1 || day > days_in_month(year, month)) {
        return std::nullopt;
    }
    return Date{year, month, day};
}

std::string format_iso_date(const Date& date) {
    char text[16];
    std::snprintf(text, sizeof text, "%04d-%02d-%02d", date.year, date.month, date.day);
    return text;
}

std::string format_us_date(const Date& date) {
    char text[16];
    std::snprintf(text, sizeof text, "%02d-%02d-%04d", date.month, date.day, date.year);
    return text;
}

std::string format_human_date(const Date& date) {
    return std::string{weekday_name(weekday(date))} + ", " + std::to_string(date.day) +
           " " + std::string{month_name(date.month)} + " " + std::to_string(date.year);
}

std::string_view month_name(int month) noexcept {
    if (month < 1 || month > 12) {
        return {};
    }
    return kMonthNames[month - 1];
}

std::string_view weekday_name(int day) noexcept {
    if (day < 0 || day > 6) {
        return {};
    }
    return kWeekdayNames[day];
}

Date today_local() {
    const std::time_t now = std::time(nullptr);
    std::tm parts{};
    localtime_r(&now, &parts);
    return Date{parts.tm_year + 1900, parts.tm_mon + 1, parts.tm_mday};
}

}  // namespace timewarp::lang::calendar
