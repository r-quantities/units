#include "calendar.hpp"

namespace udu::detail {

namespace {

constexpr std::int64_t day = 86400;
constexpr std::int64_t max_year = 999999;
constexpr std::int64_t epoch = 2440588;            // Julian day of 1970-01-01
constexpr std::int64_t first_gregorian = 2299161;  // 1582-10-15

struct Date {
    std::int64_t year, month, day;
};

/// Julian day number. The formulas are valid for years after -4800.
std::int64_t julian_day(Date d, bool gregorian) {
    std::int64_t a = (14 - d.month) / 12, y = d.year + 4800 - a,
                 m = d.month + 12 * a - 3;
    std::int64_t n = d.day + (153 * m + 2) / 5 + 365 * y + y / 4;
    return gregorian ? n - y / 100 + y / 400 - 32045 : n - 32083;
}

Date date_of(std::int64_t julian_day, bool gregorian) {
    std::int64_t b = 0, c = julian_day + 32082;
    if (gregorian) {
        std::int64_t a = julian_day + 32044;
        b = (4 * a + 3) / 146097;
        c = a - 146097 * b / 4;
    }
    std::int64_t d = (4 * c + 3) / 1461, e = c - 1461 * d / 4,
                 m = (5 * e + 2) / 153;
    return {100 * b + d - 4800 + m / 10, m + 3 - 12 * (m / 10),
            e - (153 * m + 2) / 5 + 1};
}

/// Days since 1970-01-01, or nullopt if the calendar has no such date.
std::optional<std::int64_t> days_since_epoch(Date d, Calendar calendar) {
    if (d.year < 1 || d.year > max_year || d.month < 1 || d.month > 12 ||
        d.day < 1 || d.day > 31)
        return std::nullopt;
    std::int64_t n = julian_day(d, true);
    bool gregorian =
        calendar == Calendar::proleptic_gregorian || n >= first_gregorian;
    if (!gregorian) {
        n = julian_day(d, false);
        if (n >= first_gregorian)
            return std::nullopt;  // skipped by the reform
    }
    // Day 31 of a shorter month comes back as another date.
    Date again = date_of(n, gregorian);
    if (again.month != d.month || again.day != d.day)
        return std::nullopt;
    return n - epoch;
}

std::string padded(std::int64_t n, std::size_t width) {
    std::string s = std::to_string(n);
    return s.size() < width ? std::string(width - s.size(), '0') + s : s;
}

class Reader {
public:
    Reader(std::string_view text, Calendar calendar)
        : s_(text), calendar_(calendar) {}

    Result<Fraction> run() {
        Date d{};
        if (!digits(4, 10, d.year) || !skip('-') || !digits(1, 2, d.month) ||
            !skip('-') || !digits(1, 2, d.day) || is_digit())
            return invalid("Write the date in full, as in 1970-01-31.");
        auto days = days_since_epoch(d, calendar_);
        if (!days)
            return error(Errc::invalid_date,
                         "The date " + std::string(s_.substr(0, i_)) +
                             " does not exist in the calendar.",
                         i_);
        std::int64_t minutes = 0, zone = 0;
        Fraction seconds;
        std::size_t end = i_;
        const bool t_mark = skip('T');
        bool separated = t_mark || skip_space();
        if (t_mark || (separated && is_digit())) {
            if (!time(minutes, seconds))
                return invalid("Write the time as HH:MM or HH:MM:SS.");
            end = i_;
            skip_space();
        }
        if (!read_zone(separated, zone)) {
            if (bad_zone_)
                return invalid("Write the zone as Z, UTC, GMT or +HH:MM.");
            i_ = end;
        }
        bool leap = seconds.num / seconds.den == 60;
        if (leap && ((minutes - zone) % 1440 + 1440) % 1440 != 1439)
            return invalid("A leap second can only be at 23:59:60 UTC.");
        auto t = add(seconds, Fraction{*days * day + (minutes - zone) * 60, 1});
        if (!t)
            return error(Errc::overflow, "The date has too many decimals.", i_);
        static const std::int64_t first =
            *days_since_epoch({1, 1, 1}, Calendar::standard) * day;
        static const std::int64_t last =
            (*days_since_epoch({max_year, 12, 31}, Calendar::standard) + 1) *
            day;
        // Every accepted instant can be written in the standard calendar.
        if (floor(*t) < first || floor(*t) >= last)
            return error(Errc::invalid_date, "The date is out of range.", i_);
        return *t;
    }

    std::size_t used() const { return i_; }

    static std::int64_t floor(Fraction f) {
        return f.num / f.den - (f.num % f.den < 0);
    }

private:
    static Error error(Errc code, std::string message, std::size_t length) {
        return Error{code, std::move(message), 0, length, ""};
    }

    Error invalid(std::string message) const {
        return Error{Errc::invalid_date, std::move(message),
                     std::min(i_, s_.size()), 0, ""};
    }

    bool at(char c) const { return i_ < s_.size() && s_[i_] == c; }

    bool is_digit() const {
        return i_ < s_.size() && s_[i_] >= '0' && s_[i_] <= '9';
    }

    bool skip(char c) {
        if (!at(c))
            return false;
        ++i_;
        return true;
    }

    bool skip_space() {
        std::size_t start = i_;
        while (at(' ') || at('\t'))
            ++i_;
        return i_ > start;
    }

    bool digits(std::size_t least, std::size_t most, std::int64_t& out) {
        std::size_t start = i_;
        for (out = 0; is_digit() && i_ - start < most; ++i_)
            out = out * 10 + (s_[i_] - '0');
        return i_ - start >= least;
    }

    bool time(std::int64_t& minutes, Fraction& seconds) {
        std::int64_t h = 0, m = 0, s = 0;
        if (!digits(1, 2, h) || !skip(':') || !digits(1, 2, m) || is_digit() ||
            h > 23 || m > 59)
            return false;
        minutes = h * 60 + m;
        if (!skip(':'))
            return true;
        std::size_t start = i_;
        if (!digits(1, 2, s) || is_digit() || s > 60)
            return false;
        if (at('.')) {
            ++i_;
            if (!is_digit())
                return false;
            while (is_digit())
                ++i_;
        }
        auto exact =
            to_fraction(read_decimal(s_.substr(start, i_ - start)), false);
        if (!exact)
            return false;
        seconds = *exact;
        return true;
    }

    /// Offset in minutes. False if there is none, or if it is wrong.
    bool read_zone(bool separated, std::int64_t& out) {
        std::string_view rest = s_.substr(std::min(i_, s_.size()));
        for (std::string_view utc : {"UTC", "GMT", "Z"})
            if (rest.starts_with(utc)) {
                i_ += utc.size();
                return true;
            }
        if (!separated || !(at('+') || at('-')))
            return false;
        bad_zone_ = true;
        bool negative = at('-');
        ++i_;
        std::int64_t h = 0, m = 0;
        if (!digits(1, 2, h) || (skip(':') && !is_digit()) ||
            (is_digit() && !digits(2, 2, m)) || is_digit())
            return false;
        out = h * 60 + m;
        if (m > 59 || out > 14 * 60)
            return false;
        if (negative)
            out = -out;
        bad_zone_ = false;
        return true;
    }

    std::string_view s_;
    Calendar calendar_;
    std::size_t i_ = 0;
    bool bad_zone_ = false;
};

}  // namespace

Result<Fraction> read_date(std::string_view text, Calendar calendar,
                           std::size_t& used) {
    Reader r(text, calendar);
    auto t = r.run();
    used = r.used();
    return t;
}

std::string date_text(Fraction t) {
    std::int64_t whole = Reader::floor(t), days = whole / day,
                 second = whole % day;
    if (second < 0) {
        second += day;
        --days;
    }
    std::int64_t n = days + epoch;
    Date d = date_of(n, n >= first_gregorian);
    std::string s =
        padded(d.year, 4) + "-" + padded(d.month, 2) + "-" + padded(d.day, 2);
    std::int64_t rest = t.num - whole * t.den;  // decimals * den
    if (second == 0 && rest == 0)
        return s;
    s += " " + padded(second / 3600, 2) + ":" + padded(second / 60 % 60, 2);
    if (second % 60 == 0 && rest == 0)
        return s;
    s += ":" + padded(second % 60, 2);
    if (rest == 0)
        return s;
    // The denominator divides a power of ten, because it was read from
    // decimals.
    Fraction f = *make_fraction(rest, t.den);
    s += ".";
    while (f.num != 0) {
        // One digit at a time, without overflow: 10 * num / den
        std::int64_t digit = 0, left = 0;
        for (int i = 0; i < 10; ++i) {
            if (left >= f.den - f.num) {
                left -= f.den - f.num;
                ++digit;
            } else {
                left += f.num;
            }
        }
        s += static_cast<char>('0' + digit);
        f.num = left;
    }
    return s;
}

}  // namespace udu::detail
