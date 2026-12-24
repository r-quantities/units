#include "parser.hpp"

#include "calendar.hpp"

#include <cmath>
#include <limits>

namespace udu::detail {

namespace {

constexpr int max_depth = 100;

struct Char {
    char32_t code = 0;     // 0 at the end
    std::size_t size = 0;  // bytes
};

/// Decodes the first character. Size 0 if the text is empty or not valid UTF-8.
Char decode(std::string_view s) {
    if (s.empty())
        return {};
    auto byte = [&](std::size_t i) {
        return static_cast<unsigned char>(s[i]);
    };
    unsigned b = byte(0);
    if (b < 0x80)
        return {b, 1};
    std::size_t n = b >= 0xC2 && b < 0xE0   ? 2
                    : b >= 0xE0 && b < 0xF0 ? 3
                    : b >= 0xF0 && b < 0xF5 ? 4
                                            : 0;
    if (n == 0 || s.size() < n)
        return {};
    char32_t c = b & (0xFFu >> (n + 1));
    for (std::size_t i = 1; i < n; ++i) {
        if ((byte(i) & 0xC0) != 0x80)
            return {};
        c = (c << 6) | (byte(i) & 0x3F);
    }
    if ((n == 3 && c < 0x800) || (n == 4 && c < 0x10000) || c > 0x10FFFF ||
        (c >= 0xD800 && c < 0xE000))
        return {};
    return {c, n};
}

bool is_digit(char32_t c) {
    return c >= '0' && c <= '9';
}

bool is_space(char32_t c) {
    return c == ' ' || c == '\t' || c == 0xA0 || c == 0x2009 || c == 0x202F;
}

bool is_mul(char32_t c) {
    return c == '*' || c == 0xB7 || c == 0x22C5 || c == 0xD7 || c == 0x2219 ||
           c == 0x2022;
}

bool is_div(char32_t c) {
    return c == '/' || c == 0xF7 || c == 0x2215;
}

bool is_minus(char32_t c) {
    return c == '-' || c == 0x2212;
}

/// Value of a superscript digit, or -1.
int superscript(char32_t c) {
    if (c == 0xB2 || c == 0xB3)
        return static_cast<int>(c - 0xB0);
    if (c == 0xB9)
        return 1;
    return c == 0x2070 || (c >= 0x2074 && c <= 0x2079)
               ? static_cast<int>(c - 0x2070)
               : -1;
}

/// Letters for identifiers. Beyond ASCII, everything that is not space,
/// punctuation or an operator.
bool is_letter(char32_t c) {
    if (c < 0x80)
        return (c | 0x20) - 'a' < 26u || c == '_';
    if (c < 0xC0)
        return c == 0xAA || c == 0xB0 || c == 0xB5 || c == 0xBA;  // ª ° µ º
    if (c >= 0x2000 && c < 0x2070)
        return (c >= 0x2030 && c <= 0x2034);  // ‰ ‱ ′ ″ ‴
    if (c >= 0x2070 && c < 0x20A0)
        return false;  // super and subscripts
    if (c >= 0x2200 && c < 0x2300)
        return false;  // mathematical operators
    if (c >= 0x3000 && c < 0x3021)
        return false;  // CJK punctuation
    if (c >= 0xE000 && c < 0xF900)
        return false;  // private use
    if (c >= 0xFE00 && c < 0xFE70)
        return false;  // variation selectors, small forms
    if (c >= 0xFF00 && c < 0xFF21)
        return false;  // full-width punctuation and digits
    if ((c & 0xFFFE) == 0xFFFE || c >= 0xE0000)
        return false;  // non-characters, tags
    return c != 0xD7 && c != 0xF7 && c != 0x1680 && c != 0xFEFF &&
           c != 0xFFFC && c != 0xFFFD;
}

bool is_quote_or_percent(char32_t c) {
    return c == '%' || c == '\'' || c == '"';
}

bool equals_ignoring_case(std::string_view a, std::string_view lower) {
    return a.size() == lower.size() &&
           std::equal(a.begin(), a.end(), lower.begin(), [](char x, char y) {
               return (x >= 'A' && x <= 'Z' ? static_cast<char>(x + 32) : x) ==
                      y;
           });
}

class Parser {
public:
    Parser(SystemImpl& system, std::string_view text, const Resolver& resolve,
           ParseOptions options)
        : system_(system), s_(text), resolve_(resolve), options_(options) {}

    Result<Expression> run() {
        if (auto i = find_invalid_utf8(s_); i != std::string_view::npos)
            return error(Errc::invalid_utf8, "Invalid UTF-8.", i, 1);
        while (!s_.empty() && (s_.back() == '\n' || s_.back() == '\r' ||
                               s_.back() == '\f' || s_.back() == '\v'))
            s_.remove_suffix(1);
        Expression e;
        skip_space();
        if (at_end())
            return e;
        if (!unit(e))
            return std::move(error_);
        return e;
    }

private:
    enum class Previous {
        number,
        identifier,
        parenthesis
    };

    // ---- Characters ----

    Char peek(std::size_t ahead = 0) const {
        return decode(s_.substr(std::min(i_ + ahead, s_.size())));
    }

    bool at_end() const { return i_ >= s_.size(); }

    bool at(std::string_view t) const {
        return s_.compare(i_, t.size(), t) == 0;
    }

    bool skip_space() {
        std::size_t start = i_;
        for (Char c = peek(); is_space(c.code); c = peek())
            i_ += c.size;
        return i_ > start;
    }

    /// The word at the cursor, if it is one of the reserved ones and stands
    /// alone.
    bool at_word(std::string_view lower) const {
        if (!equals_ignoring_case(s_.substr(i_, lower.size()), lower))
            return false;
        char32_t c = peek(lower.size()).code;
        return c == 0 || is_space(c) ||
               (lower != "per" && (is_digit(c) || c == '+' || is_minus(c)));
    }

    bool at_shift() const {
        return peek().code == '@' || at_word("since") || at_word("from") ||
               at_word("after") || at_word("ref");
    }

    bool fail(Error e) {
        error_ = std::move(e);
        return false;
    }

    bool syntax(std::string message, std::size_t position, std::size_t length,
                std::string suggestion = "") {
        error_ = error(Errc::syntax, std::move(message), position, length);
        error_.suggestion = std::move(suggestion);
        return false;
    }

    bool syntax_here(std::string message) {
        return syntax(std::move(message), i_, peek().size);
    }

    bool unexpected() {
        if (at_end())
            return syntax("Unexpected end of the unit.", i_, 0);
        return syntax_here("Unexpected '" +
                           std::string(s_.substr(i_, peek().size)) + "'.");
    }

    // ---- Grammar ----

    bool unit(Expression& e) {
        Char c = peek(), next = peek(c.size);
        bool negative =
            is_minus(c.code) &&
            (is_digit(next.code) || next.code == '.' || next.code == '(');
        if (negative)
            i_ += c.size;  // G2: only here
        if (!quotient(e))
            return false;
        if (negative) {
            if (!e.is_level())
                to_difference(e);
            e.coefficient.negative = !e.coefficient.negative;
        }
        skip_space();
        if (!at_end() && at_shift() && !shift(e))
            return false;
        skip_space();
        return at_end() || unexpected();
    }

    bool shift(Expression& e) {
        std::size_t start = i_;
        if (peek().code != '@') {
            if (at_word("since"))
                return date(e);
            std::size_t n = at_word("from") ? 4 : at_word("after") ? 5 : 3;
            return syntax("Use '@' for an offset or 'since' for a date.", start,
                          n, "@");
        }
        ++i_;
        skip_space();
        std::size_t number = i_;
        Char c = peek();
        bool negative = is_minus(c.code);
        if (negative || c.code == '+')
            i_ += c.size;
        std::size_t n = scan_number(s_.substr(i_));
        if (n == 0)
            return syntax("'@' takes a number.", number, peek().size);
        auto offset = to_fraction(read_decimal(s_.substr(i_, n)), negative);
        if (!offset)
            return fail(error(Errc::overflow, "The offset has too many digits.",
                              number, i_ + n - number));
        i_ += n;
        auto canon = system_.meaning(e);
        if (!canon)
            return fail(canon.error());
        if (system_.is_time(**canon))
            return syntax(
                "A time unit takes a date with 'since', not an offset with "
                "'@'.",
                start, 1);
        e.shift = *offset;
        return true;
    }

    bool date(Expression& e) {
        const std::size_t start = i_;
        auto canon = system_.meaning(e);
        if (!canon)
            return fail(canon.error());
        if (!system_.is_time(**canon) || e.is_point())
            return syntax("Only a unit of time can be followed by a date.",
                          start, 5);
        i_ += 5;
        skip_space();
        std::size_t used = 0;
        auto t = read_date(s_.substr(i_), options_.calendar, used);
        if (!t) {
            Error problem = t.error();
            problem.position += i_;
            return fail(std::move(problem));
        }
        i_ += used;
        e.shift = *t;
        e.dated = true;
        return true;
    }

    /// Products and divisions have the same precedence, left to right, but a
    /// number that divides takes the next factor with it unless strict (G3).
    bool quotient(Expression& e) {
        Previous previous;
        if (!factor(e, previous))
            return false;
        bool below = false;  // after a number that divides
        for (;;) {
            std::size_t start = i_;
            bool spaced = skip_space();
            Char c = peek();
            bool per = at_word("per");
            if (is_div(c.code) || per) {
                i_ += per ? 3 : c.size;
                skip_space();
                if (!operand(e, previous, -1, start))
                    return false;
                below = !options_.strict && previous == Previous::number;
                continue;
            }
            if (at_end() || c.code == ')' || at_shift()) {
                i_ = start;
                return true;
            }
            bool explicit_mul = true;
            if (at("**"))
                return syntax_here(
                    "An exponent must follow its unit directly.");
            if (is_mul(c.code)) {
                i_ += c.size;
            } else if (c.code == '.') {
                if (is_digit(peek(1).code))
                    return syntax_here(
                        "'.' before a digit is ambiguous: use a space or '*' "
                        "for a "
                        "product.");
                ++i_;
            } else if (is_minus(c.code) && !spaced &&
                       previous == Previous::identifier &&
                       is_letter(peek(c.size).code)) {
                i_ += c.size;
            } else if (spaced) {
                explicit_mul = false;
            } else if (previous == Previous::number &&
                       (c.code == 'e' || c.code == 'E')) {
                return syntax_here(
                    "A number followed by 'e' looks like an incomplete "
                    "exponent.");
            } else if (!(previous == Previous::number &&
                         (is_letter(c.code) || c.code == '(' ||
                          is_quote_or_percent(c.code))) &&
                       !(previous == Previous::parenthesis && c.code == '(') &&
                       !(after_superscript_ &&
                         (is_letter(c.code) || c.code == '('))) {
                return unexpected();
            }
            if (explicit_mul)
                skip_space();
            c = peek();
            if (c.code == '+' || is_minus(c.code))
                return syntax_here(
                    "A sign cannot follow a separator: an exponent goes right "
                    "after "
                    "its unit, as in m^-2.");
            if (!explicit_mul && previous == Previous::number &&
                (is_digit(c.code) || c.code == '.'))
                return syntax_here(
                    "Two numbers in a row: use '*' for a product.");
            if (!operand(e, previous, below ? -1 : 1, start))
                return false;
            below = below && previous == Previous::number;
        }
    }

    bool operand(Expression& e, Previous& previous, std::int32_t k,
                 std::size_t start) {
        Expression f;
        if (!factor(f, previous))
            return false;
        if (e.is_level() || f.is_level()) {  // L1: only times a number
            const bool number = (f.is_level() ? e : f).factors.empty();
            if (!number || (f.is_level() && k < 0))
                return fail(level_error(start));
            if (f.is_level())
                e.factors = std::move(f.factors);
            auto c = combine(e.coefficient, f.coefficient, k);
            if (!c)
                return fail(overflow_error());
            e.coefficient = std::move(*c);
            return true;
        }
        auto product = combine(e, f, k);
        if (!product)
            return fail(
                error(Errc::overflow,
                      "The unit is out of the range of exact arithmetic.",
                      start, i_ - start));
        e = std::move(*product);
        return true;
    }

    Error level_error(std::size_t start) const {
        return error(
            Errc::level_in_operation,
            "A logarithmic level can only be multiplied by a number: use "
            "its difference, such as dB instead of dBm.",
            start, i_ - start);
    }

    bool factor(Expression& e, Previous& previous) {
        std::size_t start = i_;
        Char c = peek();
        after_superscript_ = false;
        if (c.code == '(') {
            if (++depth_ > max_depth)
                return syntax_here("Too many nested parentheses.");
            ++i_;
            skip_space();
            if (!quotient(e))
                return false;
            skip_space();
            if (peek().code != ')')
                return at_end() ? syntax("Missing ')'.", start, 1)
                                : unexpected();
            ++i_;
            --depth_;
            previous = Previous::parenthesis;
        } else if (std::size_t n = scan_number(s_.substr(i_))) {
            if (!number(e, n))
                return false;
            previous = Previous::number;
        } else if (is_quote_or_percent(c.code) || is_letter(c.code)) {
            if (!identifier(e, c))
                return false;
            previous = Previous::identifier;
        } else {
            return unexpected();
        }
        after_superscript_ = false;
        return exponent(e, previous == Previous::number, start);
    }

    bool number(Expression& e, std::size_t n) {
        Decimal d = read_decimal(s_.substr(i_, n));
        int magnitude = static_cast<int>(std::to_string(d.digits).size()) +
                        d.exponent;  // 1 for 1..9
        if (d.status == Decimal::Status::zero)
            return syntax("A unit cannot be zero.", i_, n);
        if (d.status == Decimal::Status::too_long)
            return fail(error(Errc::overflow,
                              "The number has too many digits (19 at most).",
                              i_, n));
        if (d.status == Decimal::Status::overflow || magnitude > 309 ||
            magnitude < -306)
            return fail(error(Errc::overflow,
                              "The number is too large or too small.", i_, n));
        e.coefficient = from_decimal(d);
        i_ += n;
        return peek().code != '.' || syntax_here("Malformed number.");
    }

    bool identifier(Expression& e, Char first) {
        std::size_t start = i_, end = i_;
        if (!is_letter(first.code)) {
            end += first.size;
        } else {
            for (Char c = first; is_letter(c.code) || is_digit(c.code);
                 c = decode(s_.substr(end)))
                end += c.size;
        }
        const std::string_view word = s_.substr(start, end - start);
        const std::string_view name = without_digits(word);
        if (equals_ignoring_case(name, "per"))
            return syntax("'per' needs a unit before it.", start, 3);
        if (std::size_t reference = at_logarithm(word, end))
            return logarithm(e, word, reference);
        auto found = resolve_(word);
        if (!found) {
            Error problem = found.error();
            problem.position = start;
            problem.length = name.size();
            return fail(std::move(problem));
        }
        i_ = start + found->length;
        e.factors.push_back({found->symbol, 1});
        return true;
    }

    bool logarithm(Expression& e, std::string_view name,
                   std::size_t reference) {
        const std::size_t start = i_;
        const std::string_view function = name == "ln"   ? "ln"
                                          : name == "lb" ? "lb"
                                                         : "lg";
        if (++depth_ > max_depth)
            return syntax_here("Too many nested parentheses.");
        i_ = reference;
        skip_space();
        reference = i_;
        Expression inside;
        if (!quotient(inside))
            return false;
        skip_space();
        if (peek().code != ')')
            return at_end() ? syntax("Missing ')'.", start, name.size())
                            : unexpected();
        ++i_;
        --depth_;
        auto symbol = system_.intern_logarithm(function, std::move(inside));
        if (!symbol) {
            Error problem = symbol.error();
            problem.position = reference;
            problem.length = i_ - 1 - reference;
            return fail(std::move(problem));
        }
        e.factors.push_back({*symbol, 1});
        return true;
    }

    /// Where the reference starts, for example after "lg(re ", or 0.
    std::size_t at_logarithm(std::string_view name, std::size_t end) const {
        if (name != "lg" && name != "log" && name != "ln" && name != "lb")
            return 0;
        auto skip = [&] {
            for (Char c = decode(s_.substr(end)); is_space(c.code);
                 c = decode(s_.substr(end)))
                end += c.size;
        };
        skip();
        if (end >= s_.size() || s_[end] != '(')
            return 0;
        ++end;
        skip();
        if (!equals_ignoring_case(s_.substr(end, 2), "re"))
            return 0;
        end += 2;
        char32_t c = decode(s_.substr(end)).code;
        return c == ':' ? end + 1 : is_space(c) ? end : 0;
    }

    // ---- Exponents (G4) ----

    std::optional<std::int64_t> integer() {
        std::int64_t v = 0;
        std::size_t start = i_;
        for (; is_digit(peek().code); ++i_)
            v = std::min<std::int64_t>(v * 10 + (s_[i_] - '0'),
                                       std::int64_t{1} << 40);
        return i_ > start ? std::optional(v) : std::nullopt;
    }

    bool sign() {
        Char c = peek();
        if (c.code == '+' || is_minus(c.code))
            i_ += c.size;
        return is_minus(c.code);
    }

    /// num[/den] or num[.decimals]; the result is not reduced.
    bool rational(std::int64_t& num, std::int64_t& den, bool fraction) {
        bool negative = sign();
        auto n = integer();
        if (!n)
            return syntax_here("Expected an exponent.");
        num = *n;
        den = 1;
        if (peek().code == '.' && is_digit(peek(1).code)) {
            ++i_;
            std::size_t start = i_;
            auto d = integer();
            std::size_t digits = i_ - start;
            while (digits > 0 && s_[start + digits - 1] == '0')
                --digits;
            if (digits > 9)
                return fail(error(Errc::overflow,
                                  "The exponent has too many decimals.", start,
                                  i_ - start));
            std::int64_t decimals = 0;
            for (std::size_t k = 0; k < digits; ++k) {
                decimals = decimals * 10 + (s_[start + k] - '0');
                den *= 10;
            }
            if (!d || num > std::numeric_limits<std::int32_t>::max())
                return fail(error(Errc::overflow, "The exponent is too large.",
                                  start, i_ - start));
            num = num * den + decimals;
        } else if (fraction) {
            std::size_t back = i_;
            skip_space();
            if (peek().code == '/') {
                ++i_;
                skip_space();
                auto d = integer();
                if (!d)
                    return syntax_here("Expected a denominator.");
                if (*d == 0)
                    return syntax(
                        "The denominator of an exponent cannot be zero.", back,
                        i_ - back);
                den = *d;
            } else {
                i_ = back;
            }
        }
        if (negative)
            num = -num;
        return true;
    }

    bool exponent(Expression& e, bool after_number, std::size_t start) {
        std::int64_t num = 0, den = 1;
        Char c = peek();
        std::size_t position = i_;
        if (superscript(c.code) >= 0 || c.code == 0x207A || c.code == 0x207B) {
            bool negative = c.code == 0x207B;
            if (superscript(c.code) < 0)
                i_ += c.size;
            if (superscript(peek().code) < 0)
                return syntax_here("Expected a superscript digit.");
            for (c = peek(); superscript(c.code) >= 0; c = peek()) {
                num = std::min<std::int64_t>(num * 10 + superscript(c.code),
                                             std::int64_t{1} << 40);
                i_ += c.size;
            }
            if (negative)
                num = -num;
            after_superscript_ = true;
        } else if (c.code == '^' || at("**")) {
            i_ += c.code == '^' ? 1 : 2;
            if (peek().code == '(') {
                std::size_t open = i_++;
                skip_space();
                if (!rational(num, den, true))
                    return false;
                skip_space();
                if (peek().code != ')')
                    return at_end() ? syntax("Missing ')'.", open, 1)
                                    : unexpected();
                ++i_;
            } else if (!rational(num, den, false)) {
                return false;
            }
        } else if (is_digit(c.code) ||
                   (is_minus(c.code) && is_digit(peek(c.size).code))) {
            if (after_number)
                return syntax_here("Write a power of a number with '^'.");
            bool negative = sign();
            num = *integer();
            if (negative)
                num = -num;
        } else {
            return true;
        }
        c = peek();
        if (is_digit(c.code) || (c.code == '.' && is_digit(peek(1).code)))
            return syntax("Write a decimal exponent with '^', as in m^2.5.",
                          position, i_ - position + 1);
        if (c.code == '^' || at("**") || superscript(c.code) >= 0 ||
            c.code == 0x207A || c.code == 0x207B)
            return syntax_here("Repeated exponent: use parentheses.");
        auto k = make_rational(num, den);
        if (!k)
            return fail(error(Errc::overflow, "The exponent is too large.",
                              position, i_ - position));
        if (*k == Rational(1))
            return true;
        if (e.is_level())
            return fail(level_error(start));
        auto power = combine(Expression{}, e, *k);
        if (!power) {
            bool root = e.coefficient.negative && k->den != 1;
            return fail(
                error(Errc::overflow,
                      root ? "A negative number has no fractional powers."
                           : "The exponent is too large.",
                      start, i_ - start));
        }
        e = std::move(*power);
        return true;
    }

    SystemImpl& system_;
    std::string_view s_;
    const Resolver& resolve_;
    ParseOptions options_;
    std::size_t i_ = 0;
    int depth_ = 0;
    bool after_superscript_ = false;
    Error error_{};
};

}  // namespace

std::size_t find_invalid_utf8(std::string_view s) {
    for (std::size_t i = 0; i < s.size();) {
        std::size_t n = static_cast<unsigned char>(s[i]) < 0x80
                            ? 1
                            : decode(s.substr(i)).size;
        if (n == 0)
            return i;
        i += n;
    }
    return std::string_view::npos;
}

std::size_t scan_number(std::string_view s) {
    auto digits = [&](std::size_t i) {
        while (i < s.size() && is_digit(static_cast<unsigned char>(s[i])))
            ++i;
        return i;
    };
    std::size_t whole = digits(0), i = whole;
    if (i < s.size() && s[i] == '.')
        i = digits(i + 1);
    if (i == 0 || (whole == 0 && i == 1))
        return 0;
    if (i < s.size() && (s[i] == 'e' || s[i] == 'E')) {
        std::size_t j = i + 1;
        if (j < s.size() && (s[j] == '+' || s[j] == '-'))
            ++j;
        if (std::size_t end = digits(j); end > j)
            i = end;
    }
    return i;
}

std::string_view without_digits(std::string_view word) {
    while (!word.empty() && is_digit(static_cast<unsigned char>(word.back())))
        word.remove_suffix(1);
    return word;
}

bool is_identifier(std::string_view s) {
    if (s.empty() || find_invalid_utf8(s) != std::string_view::npos)
        return false;
    if (s.size() == 1 && is_quote_or_percent(static_cast<unsigned char>(s[0])))
        return true;
    if (is_digit(static_cast<unsigned char>(s[0])))
        return false;
    for (std::size_t i = 0; i < s.size();) {
        Char c = decode(s.substr(i));
        if (!is_letter(c.code) && !is_digit(c.code))
            return false;
        i += c.size;
    }
    for (std::string_view reserved : {"per", "since", "from", "after", "ref"})
        if (equals_ignoring_case(without_digits(s), reserved))
            return false;
    return true;
}

Result<Expression> parse_expression(SystemImpl& system, std::string_view text,
                                    const Resolver& resolve,
                                    ParseOptions options) {
    return Parser(system, text, resolve, options).run();
}

}  // namespace udu::detail
