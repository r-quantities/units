#include "exact.hpp"

#include <cmath>
#include <cstdio>
#include <cstring>
#include <limits>
#include <numbers>
#include <numeric>
#include <stdexcept>
#include <vector>

namespace udu {

Rational::Rational(std::int32_t n, std::int32_t d) {
    if (d == 0)
        throw std::invalid_argument("udu::Rational: zero denominator");
    if (auto r = detail::make_rational(n, d))
        *this = *r;
    else
        throw std::invalid_argument("udu::Rational: out of range");
}

namespace detail {

// ---- Rational ----

std::optional<Rational> make_rational(std::int64_t num, std::int64_t den) {
    constexpr std::int64_t limit = std::numeric_limits<std::int32_t>::max();
    if (den < 0) {
        num = -num;
        den = -den;
    }
    std::int64_t g = std::gcd(num, den);
    if (g > 1) {
        num /= g;
        den /= g;
    }
    if (num > limit || num < -limit || den > limit)
        return std::nullopt;
    Rational r;
    r.num = static_cast<std::int32_t>(num);
    r.den = static_cast<std::int32_t>(den);
    return r;
}

// The terms are below 2^62, so the sums fit in 64 bits.
std::optional<Rational> add(Rational a, Rational b) {
    if (a.den == 1 && b.den == 1)
        return make_rational(std::int64_t{a.num} + b.num, 1);
    return make_rational(
        std::int64_t{a.num} * b.den + std::int64_t{b.num} * a.den,
        std::int64_t{a.den} * b.den);
}

std::optional<Rational> mul(Rational a, Rational b) {
    return make_rational(std::int64_t{a.num} * b.num,
                         std::int64_t{a.den} * b.den);
}

// ---- PowerList ----

PowerList& PowerList::operator=(const PowerList& o) {
    if (this == &o)
        return *this;
    if (o.size_ > capacity_) {
        Power* p = new Power[o.size_];
        delete[] heap_;
        heap_ = p;
        capacity_ = o.size_;
    }
    std::copy(o.begin(), o.end(), heap_ ? heap_ : inline_);
    size_ = o.size_;
    return *this;
}

PowerList& PowerList::operator=(PowerList&& o) noexcept {
    if (this == &o)
        return *this;
    delete[] heap_;
    heap_ = o.heap_;
    size_ = o.size_;
    capacity_ = o.capacity_;
    if (!heap_)
        std::copy(o.inline_, o.inline_ + size_, inline_);
    o.heap_ = nullptr;
    o.size_ = 0;
    o.capacity_ = inline_size;
    return *this;
}

void PowerList::push(std::uint64_t base, Rational exp) {
    if (size_ == capacity_) {
        Power* p = new Power[capacity_ * 2];
        std::copy(begin(), end(), p);
        delete[] heap_;
        heap_ = p;
        capacity_ *= 2;
    }
    (heap_ ? heap_ : inline_)[size_++] = Power{base, exp};
}

std::size_t PowerList::hash() const noexcept {
    std::size_t h = size_;
    for (const Power& p : *this)
        h = mix(
            mix(h, p.base),
            (static_cast<std::uint64_t>(static_cast<std::uint32_t>(p.exp.num))
             << 32) |
                static_cast<std::uint32_t>(p.exp.den));
    return h;
}

std::optional<PowerList> combine(const PowerList& a, const PowerList& b,
                                 Rational k) {
    PowerList out;
    if (k.num == 0)
        return a;
    auto i = a.begin(), j = b.begin();
    while (i != a.end() || j != b.end()) {
        if (j == b.end() || (i != a.end() && i->base < j->base)) {
            out.push(i->base, i->exp);
            ++i;
            continue;
        }
        auto e = mul(j->exp, k);
        if (!e)
            return std::nullopt;
        if (i != a.end() && i->base == j->base) {
            e = add(i->exp, *e);
            if (!e)
                return std::nullopt;
            ++i;
        }
        if (e->num != 0)
            out.push(j->base, *e);
        ++j;
    }
    return out;
}

// ---- Factorisation ----

namespace {

std::uint64_t mul_mod(std::uint64_t a, std::uint64_t b, std::uint64_t m) {
#ifdef __SIZEOF_INT128__
    __extension__ typedef unsigned __int128 wide;
    return static_cast<std::uint64_t>(static_cast<wide>(a) * b % m);
#else
    std::uint64_t r = 0;
    for (a %= m; b; b >>= 1) {
        if (b & 1)
            r = r >= m - a ? r - (m - a) : r + a;
        a = a >= m - a ? a - (m - a) : a + a;
    }
    return r;
#endif
}

std::uint64_t pow_mod(std::uint64_t b, std::uint64_t e, std::uint64_t m) {
    std::uint64_t r = 1;
    for (b %= m; e; e >>= 1, b = mul_mod(b, b, m))
        if (e & 1)
            r = mul_mod(r, b, m);
    return r;
}

// Miller-Rabin with the first 12 primes is exact below 2^64.
bool is_prime(std::uint64_t n) {
    constexpr std::uint64_t witnesses[] = {2,  3,  5,  7,  11, 13,
                                           17, 19, 23, 29, 31, 37};
    if (n < 2)
        return false;
    for (auto p : witnesses)
        if (n % p == 0)
            return n == p;
    std::uint64_t d = n - 1;
    int s = 0;
    while (d % 2 == 0) {
        d /= 2;
        ++s;
    }
    for (auto a : witnesses) {
        std::uint64_t x = pow_mod(a, d, n);
        if (x == 1 || x == n - 1)
            continue;
        int i = 1;
        while (i < s && (x = mul_mod(x, x, n)) != n - 1)
            ++i;
        if (i == s)
            return false;
    }
    return true;
}

/// The upper 64 bits of the product.
std::uint64_t mul_high(std::uint64_t a, std::uint64_t b) {
#ifdef __SIZEOF_INT128__
    __extension__ typedef unsigned __int128 wide;
    return static_cast<std::uint64_t>(static_cast<wide>(a) * b >> 64);
#else
    const std::uint64_t half = 0xFFFFFFFF, a0 = a & half, a1 = a >> 32,
                        b0 = b & half, b1 = b >> 32;
    const std::uint64_t x = a1 * b0 + (a0 * b0 >> 32);
    const std::uint64_t y = a0 * b1 + (x & half);
    return a1 * b1 + (x >> 32) + (y >> 32);
#endif
}

/// Pollard's rho, for an odd composite n, with the cycles of Brent. Products
/// are those of Montgomery, a*b/2^64 modulo n: they need no division, and the
/// factor 1/2^64 does not change which numbers share a divisor with n.
std::uint64_t find_divisor(std::uint64_t n) {
    std::uint64_t inverse = n;  // of n modulo 2^64, right in its last 3 bits
    for (int i = 0; i < 5; ++i)
        inverse *= 2 - n * inverse;  // twice as many
    auto times = [&](std::uint64_t a, std::uint64_t b) {
        const std::uint64_t high = mul_high(a, b),
                            less = mul_high(a * b * inverse, n);
        return high >= less ? high - less : high - less + n;
    };
    auto distance = [](std::uint64_t a, std::uint64_t b) {
        return a > b ? a - b : b - a;
    };
    constexpr std::uint64_t batch = 128;  // steps for each gcd, which is slow
    for (std::uint64_t c = 1;; ++c) {
        auto step = [&](std::uint64_t x) {
            x = times(x, x);
            return x >= n - c ? x - (n - c) : x + c;
        };
        std::uint64_t x = 2, y = 2, start = 2, g = 1;
        for (std::uint64_t length = 1; g == 1; length *= 2) {
            x = y;
            for (std::uint64_t i = 0; i < length; ++i)
                y = step(y);
            for (std::uint64_t done = 0; done < length && g == 1;
                 done += batch) {
                start = y;
                std::uint64_t product = 1;
                for (std::uint64_t i = std::min(batch, length - done); i; --i) {
                    y = step(y);
                    product = times(product, distance(x, y));
                }
                g = std::gcd(product, n);
            }
        }
        if (g == n) {  // several divisors in the same batch: one by one
            do {
                start = step(start);
                g = std::gcd(distance(x, start), n);
            } while (g == 1);
        }
        if (g != n)
            return g;
    }
}

void factorise(std::uint64_t n, std::vector<std::uint64_t>& out) {
    for (std::uint64_t p = 2; p < 256 && p * p <= n; p += 1 + (p > 2))
        while (n % p == 0) {
            out.push_back(p);
            n /= p;
        }
    if (n == 1)
        return;
    if (is_prime(n))
        return out.push_back(n);
    std::uint64_t d = find_divisor(n);
    factorise(d, out);
    factorise(n / d, out);
}

}  // namespace

// ---- Magnitude ----

std::optional<Magnitude> combine(const Magnitude& a, const Magnitude& b,
                                 Rational k) {
    if (b.negative && k.den != 1)
        return std::nullopt;
    auto p = combine(a.powers, b.powers, k);
    if (!p)
        return std::nullopt;
    return Magnitude{std::move(*p),
                     a.negative != (b.negative && k.num % 2 != 0)};
}

Magnitude from_integer(std::uint64_t n) {
    std::vector<std::uint64_t> f;
    factorise(n, f);
    std::sort(f.begin(), f.end());
    Magnitude m;
    for (std::size_t i = 0, j; i < f.size(); i = j) {
        for (j = i; j < f.size() && f[j] == f[i];)
            ++j;
        m.powers.push(f[i], static_cast<std::int32_t>(j - i));
    }
    return m;
}

Decimal read_decimal(std::string_view s) {
    using Status = Decimal::Status;
    Decimal d;
    std::size_t i = 0;
    bool fraction = false, too_long = false;
    std::int64_t exponent = 0, zeros = 0;  // zeros not yet known to be trailing
    for (; i < s.size() && (s[i] == '.' || (s[i] >= '0' && s[i] <= '9')); ++i) {
        if (s[i] == '.') {
            fraction = true;
            continue;
        }
        if (fraction)
            --exponent;
        if (s[i] == '0') {
            if (d.digits)
                ++zeros;
            continue;
        }
        for (++zeros; zeros; --zeros) {
            auto digit =
                static_cast<std::uint64_t>(zeros == 1 ? s[i] - '0' : 0);
            if (d.digits >
                (std::numeric_limits<std::uint64_t>::max() - digit) / 10)
                too_long = true;
            else
                d.digits = d.digits * 10 + digit;
            if (too_long)
                break;
        }
        if (too_long)
            break;
    }
    if (too_long)
        return {Status::too_long, 0, 0};
    if (!d.digits)
        return {Status::zero, 0, 0};
    exponent += zeros;
    if (i < s.size()) {  // e or E
        bool negative = s[++i] == '-';
        if (s[i] == '-' || s[i] == '+')
            ++i;
        std::int64_t e = 0;
        for (; i < s.size(); ++i)
            e = std::min<std::int64_t>(e * 10 + (s[i] - '0'), 1000000);
        exponent += negative ? -e : e;
    }
    if (exponent > 400 || exponent < -400)
        return {Status::overflow, 0, 0};
    d.exponent = static_cast<int>(exponent);
    return d;
}

Magnitude from_decimal(const Decimal& d) {
    Magnitude m = from_integer(d.digits);
    if (d.exponent) {
        PowerList ten(2, 1);
        ten.push(5, 1);
        m.powers = *combine(m.powers, ten, d.exponent);
    }
    return m;
}

std::string to_text(const Decimal& d) {
    std::string s = std::to_string(d.digits);
    int point = static_cast<int>(s.size()) +
                d.exponent;  // position of the decimal point
    if (d.exponent >= 0 && point <= 15)
        return s + std::string(static_cast<std::size_t>(d.exponent), '0');
    if (point > 0 && d.exponent < 0)
        return s.insert(static_cast<std::size_t>(point), ".");
    if (point <= 0 && point > -4)
        return "0." + std::string(static_cast<std::size_t>(-point), '0') + s;
    if (s.size() > 1)
        s.insert(1, ".");
    return s + "e" + std::to_string(point - 1);
}

std::string to_text(double x, int digits) {
    char buffer[40];
    std::snprintf(buffer, sizeof buffer, "%.*g", digits, x);
    std::string out;
    bool point = false;  // it may have several bytes
    for (const char* p = buffer; *p != '\0'; ++p) {
        const bool usual = std::strchr("0123456789+-einfa", *p) != nullptr;
        if (usual)
            out += *p;
        else if (!point)
            out += '.';
        point = !usual;
    }
    return out;
}

// ---- Conversion to double ----

namespace {

/// Unsigned integer of any size, with just what correct rounding needs.
class Big {
public:
    Big() : w_{1} {}

    void multiply(std::uint32_t f) {
        std::uint64_t carry = 0;
        for (auto& w : w_) {
            carry += std::uint64_t{w} * f;
            w = static_cast<std::uint32_t>(carry);
            carry >>= 32;
        }
        if (carry)
            w_.push_back(static_cast<std::uint32_t>(carry));
    }

    void multiply(const Big& o) {
        std::vector<std::uint32_t> r(w_.size() + o.w_.size());
        for (std::size_t i = 0; i < w_.size(); ++i) {
            std::uint64_t carry = 0;
            for (std::size_t j = 0; j < o.w_.size(); ++j) {
                carry += r[i + j] + std::uint64_t{w_[i]} * o.w_[j];
                r[i + j] = static_cast<std::uint32_t>(carry);
                carry >>= 32;
            }
            r[i + o.w_.size()] = static_cast<std::uint32_t>(carry);
        }
        w_ = std::move(r);
        trim();
    }

    void multiply64(std::uint64_t f) {
        Big b;
        b.w_ = {static_cast<std::uint32_t>(f),
                static_cast<std::uint32_t>(f >> 32)};
        b.trim();
        multiply(b);
    }

    void shift_left(std::size_t n) {
        w_.insert(w_.begin(), n / 32, 0);
        if (n % 32)
            multiply(std::uint32_t{1} << (n % 32));
    }

    std::size_t bits() const {
        std::size_t n = (w_.size() - 1) * 32;
        for (auto top = w_.back(); top; top >>= 1)
            ++n;
        return n;
    }

    bool less(const Big& o) const {
        if (w_.size() != o.w_.size())
            return w_.size() < o.w_.size();
        return std::lexicographical_compare(w_.rbegin(), w_.rend(),
                                            o.w_.rbegin(), o.w_.rend());
    }

    void subtract(const Big& o) {  // o <= *this
        std::int64_t borrow = 0;
        for (std::size_t i = 0; i < w_.size(); ++i) {
            std::int64_t v =
                std::int64_t{w_[i]} - (i < o.w_.size() ? o.w_[i] : 0) + borrow;
            w_[i] = static_cast<std::uint32_t>(v);
            borrow = v < 0 ? -1 : 0;
        }
        trim();
    }

    bool zero() const { return w_.size() == 1 && w_[0] == 0; }

private:
    void trim() {
        while (w_.size() > 1 && w_.back() == 0)
            w_.pop_back();
    }

    std::vector<std::uint32_t> w_;
};

bool multiply_checked(std::uint64_t& a, std::uint64_t b) {
    if (b != 0 && a > std::numeric_limits<std::uint64_t>::max() / b)
        return false;
    a *= b;
    return true;
}

/// The product of base^|exp| for the powers whose exponent has that sign.
Big product_of(const PowerList& powers, bool positive) {
    Big out;
    std::uint64_t pending = 1;  // to multiply as few times as possible
    for (const Power& p : powers)
        for (long i = std::labs(p.exp.num); i > 0; --i) {
            if ((p.exp.num > 0) != positive)
                break;
            if (multiply_checked(pending, p.base))
                continue;
            out.multiply64(pending);
            pending = p.base;
        }
    out.multiply64(pending);
    return out;
}

/// num/den * 2^e, rounded to nearest even. num and den are not zero.
double divide(Big num, Big den, long e) {
    long shift = static_cast<long>(den.bits()) - static_cast<long>(num.bits());
    if (shift > 0)
        num.shift_left(static_cast<std::size_t>(shift));
    if (shift < 0)
        den.shift_left(static_cast<std::size_t>(-shift));
    e -= shift;
    if (num.less(den)) {
        num.shift_left(1);
        --e;
    }
    // Now 1 <= num/den < 2
    int keep = e >= -1022
                   ? 53
                   : static_cast<int>(std::max(53 + e + 1022,
                                               0L));  // fewer if subnormal
    std::uint64_t q = 0;
    for (int i = 0; i < keep; ++i) {
        q <<= 1;
        if (!num.less(den)) {
            num.subtract(den);
            q |= 1;
        }
        num.shift_left(1);
    }
    if (!num.less(den)) {  // the next bit is set: round up unless it is a tie
                           // with q even
        num.subtract(den);
        if (!num.zero() || (q & 1))
            ++q;
    }
    return std::ldexp(static_cast<double>(q),
                      static_cast<int>(std::max(e, -5000L) - keep + 1));
}

}  // namespace

namespace {
long double value_of(std::uint64_t base) {
    switch (base) {
        case pi_base:
            return std::numbers::pi_v<long double>;
        case e_base:
            return std::numbers::e_v<long double>;
        case ln2_base:
            return std::numbers::ln2_v<long double>;
        case ln10_base:
            return std::numbers::ln10_v<long double>;
        default:
            return static_cast<long double>(base);
    }
}
}  // namespace

long double log_of(const Magnitude& m) {
    long double l = 0;
    for (const Power& p : m.powers)
        l += std::log(value_of(p.base)) * p.exp.num / p.exp.den;
    return l;
}

double to_double(const Magnitude& m) {
    constexpr std::uint64_t exact = std::uint64_t{1} << 53;
    std::uint64_t num = 1, den = 1;
    long two = 0;
    double bits = 0;  // of both products
    bool fits = true;
    Magnitude rest;  // constants and fractional exponents
    PowerList whole;
    for (const Power& p : m.powers) {
        if (p.exp.den != 1 || is_constant(p.base)) {
            rest.powers.push(p.base, p.exp);
        } else if (p.base == 2) {
            two = p.exp.num;
        } else {
            whole.push(p.base, p.exp);
            long n = std::labs(p.exp.num);
            bits +=
                static_cast<double>(n) * std::log2(static_cast<double>(p.base));
            for (long i = 0; fits && i < n; ++i)
                fits = multiply_checked(p.exp.num > 0 ? num : den, p.base);
        }
    }
    two = std::clamp(two, -100000L, 100000L);
    double r;
    if (fits && num <= exact && den <= exact && two > -900 && two < 900) {
        r = std::ldexp(static_cast<double>(num) / static_cast<double>(den),
                       static_cast<int>(two));
    } else if (bits > 32768) {
        // Far out of range, or absurd: an estimate is enough. A double has
        // about 1000 bits at each side of the point.
        long double l = static_cast<long double>(two) * std::log(2.0L);
        for (const Power& p : whole)
            l += p.exp.num * std::log(static_cast<long double>(p.base));
        r = static_cast<double>(std::exp(l));
    } else {
        r = divide(product_of(whole, true), product_of(whole, false), two);
    }
    if (!rest.powers.empty()) {
        long double x = r;
        for (const Power& p : rest.powers) {
            long double b = value_of(p.base);
            x *= p.exp.den == 1
                     ? std::pow(b, static_cast<long double>(p.exp.num))
                     : std::pow(
                           b, static_cast<long double>(p.exp.num) / p.exp.den);
        }
        r = static_cast<double>(x);
    }
    return m.negative ? -r : r;
}

// ---- Fraction ----

namespace {
bool mul_ok(std::int64_t a, std::int64_t b, std::int64_t& out) {
    constexpr std::int64_t max = std::numeric_limits<std::int64_t>::max();
    if (a == 0 || b == 0) {
        out = 0;
        return true;
    }
    if (a < -max || b < -max || std::abs(a) > max / std::abs(b))
        return false;
    out = a * b;
    return true;
}
}  // namespace

std::optional<Fraction> make_fraction(std::int64_t num, std::int64_t den) {
    if (den == 0 || num == std::numeric_limits<std::int64_t>::min() ||
        den == std::numeric_limits<std::int64_t>::min())
        return std::nullopt;
    if (den < 0) {
        num = -num;
        den = -den;
    }
    std::int64_t g = std::gcd(num, den);
    return Fraction{num / g, den / g};
}

std::optional<Fraction> to_fraction(const Magnitude& m) {
    std::int64_t n = m.negative ? -1 : 1, d = 1;
    for (const Power& p : m.powers) {
        if (p.exp.den != 1 || is_constant(p.base) ||
            p.base > static_cast<std::uint64_t>(
                         std::numeric_limits<std::int64_t>::max()))
            return std::nullopt;
        std::int64_t& side = p.exp.num > 0 ? n : d;
        for (long i = std::labs(p.exp.num); i > 0; --i)
            if (!mul_ok(side, static_cast<std::int64_t>(p.base), side))
                return std::nullopt;
    }
    return Fraction{n, d};
}

std::optional<Fraction> to_fraction(const Decimal& d, bool negative) {
    if (d.status == Decimal::Status::zero)
        return Fraction{};
    if (d.status != Decimal::Status::ok)
        return std::nullopt;
    Magnitude m = from_decimal(d);
    m.negative = negative;
    return to_fraction(m);
}

std::optional<Fraction> add(Fraction a, Fraction b) {
    std::int64_t g = std::gcd(a.den, b.den), x, y, d;
    if (!mul_ok(a.num, b.den / g, x) || !mul_ok(b.num, a.den / g, y) ||
        !mul_ok(a.den, b.den / g, d))
        return std::nullopt;
    constexpr std::int64_t max = std::numeric_limits<std::int64_t>::max();
    if ((y > 0 && x > max - y) || (y < 0 && x < -max - y))
        return std::nullopt;
    return make_fraction(x + y, d);
}

std::optional<Fraction> mul(Fraction a, Fraction b) {
    auto x = make_fraction(a.num, b.den),
         y = make_fraction(b.num, a.den);  // cancel first
    std::int64_t n, d;
    if (!x || !y || !mul_ok(x->num, y->num, n) || !mul_ok(x->den, y->den, d))
        return std::nullopt;
    return make_fraction(n, d);
}

Result<Rational> to_rational(double x) {
    auto fail = [](const char* why) {
        return Error{Errc::overflow, std::string("The exponent ") + why, 0, 0,
                     ""};
    };
    if (!std::isfinite(x))
        return fail("is not a finite number.");
    if (std::fabs(x) > 1e6)
        return fail("is too large.");
    // Convergents of the continued fraction, until one matches up to rounding
    // error.
    double tolerance =
        4 * std::numeric_limits<double>::epsilon() *
        std::max(std::fabs(x), std::numeric_limits<double>::min());
    double rest = std::fabs(x);
    std::int64_t n0 = 0, d0 = 1, n1 = 1, d1 = 0;
    for (int i = 0; i < 40; ++i) {
        auto a = static_cast<std::int64_t>(std::floor(rest));
        std::int64_t n = a * n1 + n0, d = a * d1 + d0;
        if (d > 10000)
            break;
        if (std::fabs(static_cast<double>(n) / static_cast<double>(d) -
                      std::fabs(x)) <= tolerance)
            if (auto r = make_rational(x < 0 ? -n : n, d))
                return *r;
        n0 = n1;
        d0 = d1;
        n1 = n;
        d1 = d;
        if (rest == static_cast<double>(a))
            break;
        rest = 1 / (rest - static_cast<double>(a));
        if (rest > 1e9)
            break;
    }
    return fail(
        "is not a simple fraction: round it, for example to two or three "
        "decimals.");
}

}  // namespace detail

}  // namespace udu
