// Unit and its algebra.
#include "calendar.hpp"
#include "core.hpp"

#include <algorithm>
#include <cmath>
#include <cstdio>

namespace udu {

namespace detail {

Error null_unit() {
    return error(Errc::null_unit, "The unit is empty.");
}

std::optional<Error> check(Unit a, Unit b) {
    if (!a || !b)
        return null_unit();
    if (Access::node(a)->system != Access::node(b)->system)
        return error(Errc::different_systems,
                     "The units belong to different systems.");
    return std::nullopt;
}

/// Place of a pair of units in small per-thread tables.
std::size_t slot_of(const Node* a, const Node* b, std::int32_t k) {
    std::size_t h =
        mix(reinterpret_cast<std::uintptr_t>(a) + static_cast<std::size_t>(k),
            reinterpret_cast<std::uintptr_t>(b));
    return h ^ (h >> 17);
}

}  // namespace detail

using detail::Access;
using detail::check;
using detail::Expression;
using detail::Node;
using detail::null_unit;

namespace {

Result<Unit> intern(const Node* like, std::optional<Expression> e) {
    if (!e)
        return detail::overflow_error();
    auto n = like->system->intern(std::move(*e));
    if (!n)
        return n.error();
    return Access::unit(*n);
}

Error level_error() {
    return detail::error(Errc::level_in_operation,
                         "A logarithmic level cannot be multiplied, divided or "
                         "raised: use its difference, such as dB instead of "
                         "dBm.");
}

/// a * b^k with k = 1 or -1. The last results are kept per thread, because the
/// same pair is usually combined many times. Nodes are never freed and system
/// ids never reused, so an entry cannot become wrong.
Result<Unit> combine(Unit a, Unit b, std::int32_t k) {
    if (auto e = check(a, b))
        return *e;

    struct Slot {
        std::uint64_t system = 0;
        const Node *a = nullptr, *b = nullptr, *result = nullptr;
        std::int32_t k = 0;
    };

    thread_local Slot slots[256];
    const Node *x = Access::node(a), *y = Access::node(b);
    Slot& slot = slots[detail::slot_of(x, y, k) % 256];
    if (slot.a == x && slot.b == y && slot.k == k &&
        slot.system == x->system->id)
        return Access::unit(slot.result);
    if (x->expression.is_level() || y->expression.is_level())
        return level_error();
    auto r = intern(x, detail::combine(x->expression, y->expression, k));
    if (r)
        slot = {x->system->id, x, y, Access::node(*r), k};
    return r;
}

}  // namespace

// ---- Unit ----

Kind Unit::kind() const noexcept {
    using Type = detail::Canon::Type;
    if (!node_ || !node_->canon->is_point())
        return Kind::linear;
    return node_->canon->type == Type::level     ? Kind::logarithmic
           : node_->canon->type == Type::instant ? Kind::time
                                                 : Kind::offset;
}

std::span<const Term> Unit::terms() const noexcept {
    if (!node_)
        return {};
    return {node_->terms.data(), node_->terms.size()};
}

Unit Unit::difference() const {
    return node_ ? Access::unit(node_->difference) : Unit();
}

Unit Unit::base() const {
    if (!node_)
        return {};
    Expression e;
    for (const detail::Power& p : node_->canon->dimension) {
        detail::Factor f{node_->system->base(p.base).symbol, p.exp};
        auto one = detail::combine(e, Expression{{}, {f}, {}},
                                   1);  // keeps the factors sorted
        e = std::move(*one);            // cannot overflow: no repeated factors
    }
    e.dated = kind() == Kind::time;
    return Access::unit(*node_->system->intern(std::move(e)));
}

Coefficient Unit::coefficient() const {
    return node_ ? detail::coefficient_of(node_->expression.coefficient)
                 : Coefficient{};
}

Unit Unit::numerator() const {
    if (!node_ || kind() != Kind::linear)
        return *this;
    Expression e = node_->expression;
    std::erase_if(e.factors, [](const auto& f) { return f.exp.num < 0; });
    return Access::unit(*node_->system->intern(std::move(e)));
}

Unit Unit::denominator() const {
    if (!node_)
        return {};
    Expression e;
    if (kind() == Kind::linear)
        for (const detail::Factor& f : node_->expression.factors)
            if (f.exp.num < 0)
                e.factors.push_back({f.symbol, *detail::mul(f.exp, -1)});
    return Access::unit(*node_->system->intern(std::move(e)));
}

std::string Unit::origin() const {
    return kind() == Kind::time ? detail::date_text(node_->canon->offset) : "";
}

std::string Unit::str() const {
    return node_ ? node_->text : "";
}

std::string Unit::str(const Format& f) const {
    if (!node_)
        return "";
    const bool one = node_->text == "1";
    if (!one && kind() == Kind::linear)
        return detail::to_text(node_->expression, f);
    Format inside = f;
    inside.quote = {};
    inside.separator = " ";
    std::string out(f.quote);
    out +=
        one ? std::string(f.one) : detail::to_text(node_->expression, inside);
    out += f.quote;
    return out;
}

bool operator==(Unit a, Unit b) noexcept {
    const Node *x = Access::node(a), *y = Access::node(b);
    return x == y || (x && y && x->canon == y->canon);
}

bool same_expression(Unit a, Unit b) noexcept {
    return Access::node(a) == Access::node(b);
}

Relation relation(Unit a, Unit b) noexcept {
    if (check(a, b))
        return Relation::incompatible;
    using Type = detail::Canon::Type;
    const detail::Canon &p = *Access::node(a)->canon,
                        &q = *Access::node(b)->canon;
    if ((p.type == Type::instant) != (q.type == Type::instant))
        return Relation::incompatible;
    // As a quantity, dB is a level whose reference is 1: 10 dB is 10.
    static const detail::PowerList none{};
    const detail::PowerList &x = p.ratio ? none : p.reduced,
                            &y = q.ratio ? none : q.reduced;
    if (x == y)
        return Relation::same_dimension;
    bool logarithmic =
        p.ratio || q.ratio || p.type == Type::level || q.type == Type::level;
    bool reciprocal = !logarithmic && x.size() == y.size() &&
                      std::equal(x.begin(), x.end(), y.begin(),
                                 [](const auto& i, const auto& j) {
                                     return i.base == j.base &&
                                            i.exp.num == -j.exp.num &&
                                            i.exp.den == j.exp.den;
                                 });
    return reciprocal ? Relation::reciprocal : Relation::incompatible;
}

std::string describe(Unit u) {
    if (!u || u.kind() != Kind::linear)
        return u.str();
    const Unit base = u.base();
    auto factor = try_converter(u, base);
    if (!factor)
        return u.str();
    char number[40];
    std::snprintf(number, sizeof number, "%.15g", (*factor)(1));
    if (base.str() == "1")
        return number;
    if (std::string_view(number) == "1")
        return base.str();
    return number + (" " + base.str());
}

Result<Unit> try_multiply(Unit a, Unit b) {
    return combine(a, b, 1);
}

Result<Unit> try_divide(Unit a, Unit b) {
    return combine(a, b, -1);
}

Result<Unit> try_pow(Unit u, Rational k) {
    if (!u)
        return null_unit();
    const Node* n = Access::node(u);
    if (k == Rational(1))
        return u;
    if (n->expression.is_level())
        return level_error();
    if (n->expression.coefficient.negative && k.den != 1)
        return detail::error(Errc::overflow,
                             "A negative number has no fractional powers.");
    return intern(n, detail::combine(Expression{}, n->expression, k));
}

Result<Unit> try_pow(Unit u, double k) {
    if (u && Access::node(u)->text == "1")
        return u;
    auto exponent = detail::to_rational(k);
    if (!exponent)
        return exponent.error();
    return try_pow(u, *exponent);
}

Unit simplify(Unit u) {
    if (!u)
        return u;
    const Node* n = Access::node(u);
    Expression e = n->expression;
    detail::Magnitude factor;
    if (e.is_point())
        return u;
    auto& f = e.factors;
    for (std::size_t i = 0; i < f.size(); ++i)
        for (std::size_t j = 0; j < f.size() && f[i].exp.num > 0; ++j) {
            const detail::Canon *x = f[i].symbol->canon,
                                *y = f[j].symbol->canon;
            if (f[j].exp.num >= 0 || !(x->dimension == y->dimension))
                continue;
            auto sum = detail::add(f[i].exp, f[j].exp);
            auto ratio = detail::combine(x->magnitude, y->magnitude, -1);
            if (!sum || !ratio)
                continue;
            // x^p * y^-q is (x/y)^min(p, q) times what is left of the larger
            // one
            Rational shared =
                sum->num < 0 ? f[i].exp : *detail::mul(f[j].exp, -1);
            auto total = detail::combine(factor, *ratio, shared);
            if (!total)
                continue;
            factor = std::move(*total);
            f[i].exp = sum->num > 0 ? *sum : Rational(0);
            f[j].exp = sum->num < 0 ? *sum : Rational(0);
        }
    std::erase_if(f, [](const auto& x) { return x.exp.num == 0; });
    auto r = intern(n, std::move(e));
    double value = detail::to_double(factor);
    if (!r || !std::isfinite(value) || value == 0)
        return u;
    return *r;
}

Result<Unit> try_log(Unit u, double base) {
    if (!u)
        return null_unit();
    if (!(base > 0) || base == 1 || !std::isfinite(base))
        return detail::error(Errc::wrong_base,
                             "The base of a logarithm must be a positive "
                             "number other than 1.");
    if (u.kind() == Kind::time)
        return detail::error(Errc::offset_in_operation,
                             "Dates have no logarithm: '" + u.str() + "'.");
    const Node* n = Access::node(u);
    const char* function = base == 2 ? "lb" : base == 10 ? "lg" : "ln";
    Expression e;
    if (base != 2 && base != 10 && base != std::exp(1.0)) {
        const double scale = std::log(base);
        char digits[40];
        std::snprintf(digits, sizeof digits, "%.17g", std::fabs(scale));
        std::replace(digits, digits + sizeof digits, ',', '.');  // locales
        e.coefficient = detail::from_decimal(detail::read_decimal(digits));
        e.coefficient.negative = scale < 0;
    }
    auto symbol = n->system->intern_logarithm(function, n->expression);
    if (!symbol)
        return symbol.error();
    e.factors.push_back({*symbol, 1});
    return intern(n, std::move(e));
}

namespace {

/// What a level measures, as written: 1 mW for lg(re 1 mW). The base unit for
/// named levels such as dBm, 1 for dB, and null for the rest.
Unit reference_of(Unit u) {
    const Node* n = Access::node(u);
    if (n->canon->ratio)
        return Access::unit(*n->system->intern(Expression{}));
    if (u.kind() != Kind::logarithmic)
        return {};
    const Expression& e = n->expression;
    if (e.is_level() && e.factors[0].symbol->reference)
        return Access::unit(e.factors[0].symbol->reference);
    return u.base();
}

}  // namespace

Result<Unit> try_exp(Unit u, double base) {
    if (!u)
        return null_unit();
    const Unit to = reference_of(u);
    if (!to)
        return detail::error(
            Errc::wrong_base,
            "The power operation is only allowed with logarithmic units, and "
            "not with '" +
                u.str() + "'.");
    auto c = try_converter(u, to);
    if (!c)
        return c.error();
    const double one = (*c)(0), actual = (*c)(1) / one;
    if (!std::isfinite(actual) || actual == 0)
        return detail::error(Errc::overflow,
                             "The base of the logarithmic unit '" + u.str() +
                                 "' is out of the range of a double.");
    if (!(std::fabs(actual - base) <= 1e-8 * actual)) {
        char numbers[100];
        std::snprintf(numbers, sizeof numbers,
                      "%.15g is the wrong base in power operations with '",
                      base);
        std::string message = numbers + u.str();
        std::snprintf(numbers, sizeof numbers, "': it must be %.15g.", actual);
        return detail::error(Errc::wrong_base, message + numbers);
    }
    return to;
}

}  // namespace udu
