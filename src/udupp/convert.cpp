// Converter, sums and comparisons.
#include "core.hpp"

#include <cmath>
#include <cstdio>
#include <limits>
#include <numeric>

namespace udu {

using detail::Access;
using detail::Canon;
using detail::Fraction;
using detail::Magnitude;
using detail::Node;

namespace {

using MaybeFraction = std::optional<Fraction>;

constexpr std::int64_t exact_limit = std::int64_t{1} << 53;

bool is_exact(std::int64_t n) {
    return n <= exact_limit && n >= -exact_limit;
}

/// Correctly rounded if both parts are exact doubles.
double value_of(Fraction f) {
    return static_cast<double>(f.num) / static_cast<double>(f.den);
}

Fraction negate(Fraction f) {
    return {-f.num, f.den};
}

MaybeFraction multiply(MaybeFraction a, MaybeFraction b) {
    return a && b ? detail::mul(*a, *b) : std::nullopt;
}

MaybeFraction sum(MaybeFraction a, MaybeFraction b) {
    return a && b ? detail::add(*a, *b) : std::nullopt;
}

/// A constant to add: exact if possible, and always as a number.
struct Shift {
    MaybeFraction exact = Fraction{};
    long double value = 0;
};

/// (x*p + r)/q for x*ratio + shift, with as few roundings as possible.
template <class Affine>
bool set_affine(Affine& a, const Magnitude& ratio, const Shift& shift) {
    const double factor = to_double(ratio);
    if (!std::isfinite(factor) || factor == 0 ||
        !std::isfinite(static_cast<double>(shift.value)))
        return false;
    auto f = detail::to_fraction(ratio);
    a.p = factor;
    if (shift.exact && shift.exact->num == 0) {
        if (f && (f->num == 1 || f->num == -1) && is_exact(f->den)) {
            a.p = 1;  // one rounding only
            a.q = static_cast<double>(f->num * f->den);
        }
        return true;
    }
    a.r =
        shift.exact ? value_of(*shift.exact) : static_cast<double>(shift.value);
    if (!f || !shift.exact || f->den == 1)
        return true;
    // With integers, 212 degF gives exactly 100 degC
    const Fraction s = *shift.exact;
    if (!detail::add(Fraction{1, f->den}, Fraction{1, s.den}))
        return true;  // the common denominator overflows
    const std::int64_t q = f->den / std::gcd(f->den, s.den) * s.den;
    auto p = detail::mul(*f, Fraction{q, 1}),
         r = detail::mul(s, Fraction{q, 1});
    if (p && r && is_exact(p->num) && is_exact(r->num) && is_exact(q)) {
        a.p = static_cast<double>(p->num);
        a.r = static_cast<double>(r->num);
        a.q = static_cast<double>(q);
    }
    return true;
}

/// log(m), as the scale of a logarithm: exact for powers of its base.
Shift logarithm(const Magnitude& m, const Magnitude& scale) {
    const long double scale_value =
        std::exp(detail::log_of(scale)) * (scale.negative ? -1 : 1);
    Shift out{std::nullopt, detail::log_of(m) / scale_value};
    if (m.powers.empty()) {
        out.exact = Fraction{};
        return out;
    }
    // m = b^k, where b is 2, 10 or e, has the logarithm k*log(b)
    const detail::Power first = *m.powers.begin();
    Magnitude log;
    if (m.powers.size() == 1 && first.base == 2)
        log.powers.push(detail::ln2_base, 1);
    else if (m.powers.size() == 2 && first.base == 2 &&
             m.powers.begin()[1].base == 5 &&
             m.powers.begin()[1].exp == first.exp)
        log.powers.push(detail::ln10_base, 1);
    else if (m.powers.size() != 1 || first.base != detail::e_base)
        return out;
    auto ratio = detail::combine(log, scale, -1);
    out.exact = multiply(ratio ? detail::to_fraction(*ratio) : std::nullopt,
                         Fraction{first.exp.num, first.exp.den});
    return out;
}

template <class T>
T power_of(T x, int base) {
    return base == 0   ? std::exp2(x)
           : base == 1 ? std::pow(T{10}, x)
                       : std::exp(x);
}

template <class T>
T log_in(T x, int base) {
    return base == 0 ? std::log2(x) : base == 1 ? std::log10(x) : std::log(x);
}

}  // namespace

// ---- Converter ----

namespace {

std::string cannot_convert(Unit from, Unit to) {
    return "cannot convert " + from.str() + " into " + to.str() + ".";
}

std::string different_quantities(Unit from, Unit to) {
    return "The units measure different quantities: " +
           cannot_convert(from, to);
}

}  // namespace

Result<Converter> Access::converter(Unit from, Unit to,
                                    ConvertOptions options) {
    using Op = Converter::Op;
    using Type = Canon::Type;
    if (auto e = check(from, to))
        return *e;
    const Canon &x = *node(from)->canon, &y = *node(to)->canon;
    Converter c;
    if (&x == &y)
        return c;
    const Relation r = relation(from, to);
    const std::string pair = "'" + from.str() + "' and '" + to.str() + "'";
    const Error out_of_range =
        detail::error(Errc::overflow, "The factor between " + pair +
                                          " is out of the range of a double.");
    if (r == Relation::incompatible)
        return detail::error(
            Errc::not_convertible,
            (x.type == Type::instant) != (y.type == Type::instant)
                ? "One of the units has a date, and the other has not: " +
                      cannot_convert(from, to)
                : different_quantities(from, to));
    if (r == Relation::reciprocal && !options.allow_reciprocal)
        return detail::error(
            Errc::reciprocal_only,
            "The units are reciprocal: " + cannot_convert(from, to) +
                " It must be requested explicitly.");

    if (r == Relation::reciprocal) {
        if (x.offset.num != 0 || y.offset.num != 0)
            return detail::error(Errc::offset_in_operation,
                                 "A unit with an offset has no reciprocal.");
        auto ratio = detail::combine(x.magnitude, y.magnitude, 1);
        if (!ratio)
            return detail::overflow_error();
        c.op_ = Op::reciprocal;
        c.first_.p = 1 / to_double(*ratio);
        if (!std::isfinite(c.first_.p) || c.first_.p == 0)
            return out_of_range;
        return c;
    }

    const bool log_x = x.ratio || x.type == Type::level,
               log_y = y.ratio || y.type == Type::level;
    if (log_x != log_y) {
        // Two steps through the quantity divided by the reference of the level
        const Canon &level = log_x ? x : y, &plain = log_x ? y : x;
        auto ratio =
            log_x ? detail::combine(level.reference, plain.magnitude, -1)
                  : detail::combine(plain.magnitude, level.reference, -1);
        if (!ratio)
            return detail::overflow_error();
        Magnitude scale;  // of the exponent, without the logarithm of the base
        scale.negative = level.magnitude.negative;
        c.base_ = Converter::Base::e;
        for (const detail::Power& p : level.magnitude.powers) {
            const bool ln2 = p.base == detail::ln2_base,
                       ln10 = p.base == detail::ln10_base;
            if ((ln2 || ln10) && p.exp == Rational(1) &&
                c.base_ == Converter::Base::e)
                c.base_ = ln2 ? Converter::Base::two : Converter::Base::ten;
            else
                scale.powers.push(p.base, p.exp);
        }
        Shift shift;
        bool ok = false;
        if (log_x) {
            c.op_ = Op::exponential;
            shift.exact = negate(plain.offset);
            shift.value = value_of(*shift.exact);
            ok = set_affine(c.first_, scale, {}) &&
                 set_affine(c.last_, *ratio, shift);
        } else {
            c.op_ = Op::logarithm;
            shift.exact = multiply(detail::to_fraction(*ratio), plain.offset);
            shift.value = static_cast<long double>(to_double(*ratio)) *
                          value_of(plain.offset);
            if (plain.offset.num == 0)
                shift = {};
            ok = set_affine(c.first_, *ratio, shift) &&
                 set_affine(c.last_, *detail::combine(Magnitude{}, scale, -1),
                            {});
        }
        if (!ok)
            return out_of_range;
        return c;
    }

    auto ratio = detail::combine(x.magnitude, y.magnitude, -1);
    if (!ratio)
        return detail::overflow_error();
    const long double factor = to_double(*ratio);
    Shift shift;
    if (log_x) {
        auto references = detail::combine(x.reference, y.reference, -1);
        if (!references)
            return detail::overflow_error();
        shift = logarithm(*references, y.magnitude);
    } else if (x.type == Type::instant) {
        // y = (from.magnitude*x + from.offset - to.offset)/to.magnitude
        auto seconds = detail::add(x.offset, negate(y.offset));
        auto inverse = *detail::combine(Magnitude{}, y.magnitude, -1);
        shift.exact = multiply(seconds, detail::to_fraction(inverse));
        shift.value = (static_cast<long double>(x.offset.num) / x.offset.den -
                       static_cast<long double>(y.offset.num) / y.offset.den) *
                      static_cast<long double>(to_double(inverse));
    } else if (x.offset.num != 0 || y.offset.num != 0) {
        // y = factor*(x + from.offset) - to.offset
        shift.exact = sum(multiply(detail::to_fraction(*ratio), x.offset),
                          negate(y.offset));
        shift.value = factor * value_of(x.offset) - value_of(y.offset);
    }
    if (!set_affine(c.first_, *ratio, shift))
        return out_of_range;
    const auto& a = c.first_;
    c.op_ = a.r != 0 || (a.p != 1 && a.q != 1) ? Op::affine
            : a.q != 1                         ? Op::divide
            : a.p != 1                         ? Op::multiply
                                               : Op::identity;
    return c;
}

Result<Converter> try_converter(Unit from, Unit to, ConvertOptions o) {
    if (!from || !to)
        return detail::null_unit();

    struct Slot {
        std::uint64_t system = 0;
        const Node *from = nullptr, *to = nullptr;
        Converter converter;
    };

    thread_local Slot slots[64];
    const Node *x = Access::node(from), *y = Access::node(to);
    Slot& slot = slots[detail::slot_of(x, y, 0) % 64];
    if (slot.from == x && slot.to == y && slot.system == x->system->id)
        return slot.converter;
    auto c = Access::converter(from, to, o);
    if (c && !o.allow_reciprocal)
        slot = {x->system->id, x, y, *c};
    return c;
}

bool Converter::is_identity() const noexcept {
    return op_ == Op::identity;
}

double Converter::operator()(double x) const noexcept {
    const int base = static_cast<int>(base_);
    switch (op_) {
        case Op::identity:
            return x;
        case Op::multiply:
            return x * first_.p;
        case Op::divide:
            return x / first_.q;
        case Op::affine:
            return first_(x);
        case Op::reciprocal:
            return first_.p / x;
        case Op::exponential:
            return last_(power_of(first_(x), base));
        case Op::logarithm:
            return last_(log_in(first_(x), base));
    }
    return x;
}

template <class T>
void Converter::run(const T* in, T* out, std::size_t n) const noexcept {
    const Affine f = first_,
                 g = last_;  // locals, so that loops can be vectorised
    const double p = f.p, q = f.q, r = f.r;
    auto each = [&](auto step) {
        for (std::size_t i = 0; i < n; ++i)
            out[i] = static_cast<T>(step(static_cast<double>(in[i])));
    };
    switch (op_) {
        case Op::identity:
            if (in != out)
                std::copy(in, in + n, out);
            break;
        case Op::multiply:
            each([=](double x) { return x * p; });
            break;
        case Op::divide:
            each([=](double x) { return x / q; });
            break;
        case Op::affine:
            if (q == 1)
                each([=](double x) { return x * p + r; });
            else
                each([=](double x) { return (x * p + r) / q; });
            break;
        case Op::reciprocal:
            each([=](double x) { return p / x; });
            break;
        case Op::exponential:
            each([=, b = static_cast<int>(base_)](double x) {
                return g(power_of(f(x), b));
            });
            break;
        case Op::logarithm:
            each([=, b = static_cast<int>(base_)](double x) {
                return g(log_in(f(x), b));
            });
            break;
    }
}

namespace {
void check_sizes(std::size_t in, std::size_t out) {
    if (in != out)
        throw Exception(detail::error(
            Errc::size_mismatch, "Input and output have different sizes."));
}
}  // namespace

void Converter::operator()(std::span<const double> in,
                           std::span<double> out) const {
    check_sizes(in.size(), out.size());
    run(in.data(), out.data(), in.size());
}

void Converter::operator()(std::span<const float> in,
                           std::span<float> out) const {
    check_sizes(in.size(), out.size());
    run(in.data(), out.data(), in.size());
}

std::string Converter::expression(std::string_view x) const {
    auto number = [](double v) {
        char buffer[40];
        std::snprintf(buffer, sizeof buffer, "%.15g", v);
        return std::string(buffer);
    };
    auto affine = [&](const Affine& a, std::string s) {
        const double factor = a.p / a.q, shift = a.r / a.q;
        if (factor != 1)
            s = number(factor) + "*" + s;
        if (shift != 0)
            s += (shift < 0 ? " - " : " + ") + number(std::fabs(shift));
        return s;
    };
    const std::string s(x);
    if (op_ == Op::reciprocal)
        return number(first_.p) + "/" + s;
    if (op_ == Op::exponential || op_ == Op::logarithm) {
        static const char* const names[2][3] = {{"2^", "10^", "exp"},
                                                {"log2", "log10", "log"}};
        std::string inside = affine(first_, s);
        if (inside != s || s.front() != '(')
            inside = "(" + inside + ")";
        return affine(
            last_,
            names[op_ == Op::logarithm][static_cast<int>(base_)] + inside);
    }
    return affine(first_, s);
}

// ---- Sums and comparisons ----

namespace {

/// For numbers that are added: dB only goes with dB, and never with 1.
Result<Converter> convert_difference(Unit from, Unit to) {
    const Canon &x = *Access::node(from)->canon, &y = *Access::node(to)->canon;
    if (!(x.reduced == y.reduced))
        return detail::error(Errc::not_convertible,
                             different_quantities(from, to));
    return try_converter(from, to);
}

Error point_error(Unit u, std::string message) {
    return detail::error(u.kind() == Kind::logarithmic
                             ? Errc::level_in_operation
                             : Errc::offset_in_operation,
                         std::move(message));
}

}  // namespace

Result<Combined> try_combine(Unit a, Unit b, Operation op) {
    if (auto e = detail::check(a, b))
        return *e;
    if (op == Operation::compare) {
        auto c = try_converter(b, a);
        if (!c)
            return c.error();
        return Combined{Unit(), Converter(), *c};
    }
    const Canon &x = *Access::node(a)->canon, &y = *Access::node(b)->canon;
    const bool minus = op == Operation::subtract;
    if (x.is_point() && y.is_point()) {
        if (!minus)
            return point_error(
                a, "Two units with their own zero cannot be added: '" +
                       a.str() + "' and '" + b.str() +
                       "'. One must be a difference, such as '" +
                       b.difference().str() + "'.");
        if (x.type != y.type)
            return detail::error(
                Errc::not_convertible,
                "The units have different scales: " + cannot_convert(b, a) +
                    " Convert one of them first.");
        auto c = try_converter(b, a);
        if (!c)
            return c.error();
        return Combined{a.difference(), Converter(), *c};
    }
    if (y.is_point()) {
        if (minus)
            return point_error(
                b, "'" + b.str() +
                       "' has its own zero and cannot be subtracted "
                       "from the difference '" +
                       a.str() + "'.");
        auto c = convert_difference(a, b.difference());
        if (!c)
            return c.error();
        return Combined{b, *c, Converter()};
    }
    auto c = convert_difference(b, a.difference());
    if (!c)
        return c.error();
    return Combined{a, Converter(), *c};
}

}  // namespace udu
