// Exact arithmetic: rational exponents, products of powers and small fractions.
#pragma once

#include "udu/udu.hpp"

#include <algorithm>
#include <cstdint>
#include <cstring>
#include <optional>
#include <string>

namespace udu::detail {

// ---- Rational: false or nullopt on overflow ----

std::optional<Rational> make_rational(std::int64_t num, std::int64_t den);
std::optional<Rational> add(Rational a, Rational b);
std::optional<Rational> mul(Rational a, Rational b);

// ---- Products of powers ----

/// base^exp. The base is a prime or one of the constants below in magnitudes,
/// and an index in dimensions.
struct Power {
    std::uint64_t base;
    Rational exp;

    friend bool operator==(const Power&, const Power&) = default;
};

// Irrational constants. The numbers only have to differ from every prime.
constexpr std::uint64_t pi_base = 1, e_base = 4, ln2_base = 6, ln10_base = 8;

constexpr bool is_constant(std::uint64_t base) {
    return base == pi_base || base == e_base || base == ln2_base ||
           base == ln10_base;
}

/// Powers sorted by base, without zero exponents. Up to `inline_size` need no
/// allocation.
class PowerList {
public:
    PowerList() = default;

    PowerList(std::uint64_t base, Rational exp) { push(base, exp); }

    PowerList(const PowerList& o) { *this = o; }

    PowerList(PowerList&& o) noexcept { *this = std::move(o); }

    PowerList& operator=(const PowerList& o);
    PowerList& operator=(PowerList&& o) noexcept;

    ~PowerList() { delete[] heap_; }

    const Power* begin() const { return data(); }

    const Power* end() const { return data() + size_; }

    std::size_t size() const { return size_; }

    bool empty() const { return size_ == 0; }

    /// The base must be greater than the last one.
    void push(std::uint64_t base, Rational exp);

    std::size_t hash() const noexcept;

    friend bool operator==(const PowerList& a, const PowerList& b) noexcept {
        return a.size_ == b.size_ && std::equal(a.begin(), a.end(), b.begin());
    }

private:
    static constexpr std::size_t inline_size = 8;

    const Power* data() const { return heap_ ? heap_ : inline_; }

    Power inline_[inline_size];
    Power* heap_ = nullptr;
    std::size_t size_ = 0, capacity_ = inline_size;
};

/// a * b^k, or nullopt if an exponent overflows.
std::optional<PowerList> combine(const PowerList& a, const PowerList& b,
                                 Rational k = 1);

// ---- Magnitudes ----

/// An exact, non-zero real number.
struct Magnitude {
    PowerList powers;
    bool negative = false;

    bool is_one() const { return !negative && powers.empty(); }

    friend bool operator==(const Magnitude&, const Magnitude&) = default;
};

/// a * b^k. Fails on overflow and on fractional powers of negative numbers.
std::optional<Magnitude> combine(const Magnitude& a, const Magnitude& b,
                                 Rational k = 1);

Magnitude from_integer(std::uint64_t n);  // n > 0

struct Decimal {
    enum class Status {
        ok,
        zero,
        too_long,
        overflow
    } status = Status::ok;
    std::uint64_t digits = 0;  // without trailing zeros
    int exponent = 0;          // value = digits * 10^exponent
};

/// Reads digits[.digits][e[+-]digits], which must be well formed.
Decimal read_decimal(std::string_view s);
Magnitude from_decimal(const Decimal&);
/// Shortest usual spelling: 1000, 0.001, 1.5e+30 is written 1.5e30.
std::string to_text(const Decimal&);

/// As "%.*g" of printf, but always with a decimal point: that of printf depends
/// on the locale of the program.
std::string to_text(double, int digits);

/// Natural logarithm of the absolute value. Never out of range.
long double log_of(const Magnitude&);

/// Nearest double. Exact input (integer exponents, no constants) is always
/// correctly rounded. The result may be 0 or infinite if the value is out of
/// range.
double to_double(const Magnitude&);

// ---- Fractions ----

/// num/den in lowest terms with den > 0. Used for offsets, which need sums.
struct Fraction {
    std::int64_t num = 0, den = 1;

    friend bool operator==(const Fraction&, const Fraction&) = default;
};

/// Simplest fraction equal to `x` up to rounding error, with a denominator of
/// at most 10000.
Result<Rational> to_rational(double x);

std::optional<Fraction> make_fraction(std::int64_t num, std::int64_t den);
std::optional<Fraction> to_fraction(
    const Magnitude&);  // nullopt if irrational or too large
std::optional<Fraction> to_fraction(const Decimal&, bool negative);
std::optional<Fraction> add(Fraction, Fraction);
std::optional<Fraction> mul(Fraction, Fraction);

inline std::size_t mix(std::size_t h, std::uint64_t v) {
    std::uint64_t x =
        (static_cast<std::uint64_t>(h) ^ v) * 0x9E3779B97F4A7C15ull;
    return static_cast<std::size_t>(x ^ (x >> 29));
}

}  // namespace udu::detail
