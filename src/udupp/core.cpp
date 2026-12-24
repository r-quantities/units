#include "core.hpp"

#include "calendar.hpp"

#include <atomic>
#include <cmath>
#include <functional>
#include <limits>

namespace udu::detail {

namespace {

std::size_t hash_of(const Magnitude& m) {
    return mix(m.powers.hash(), m.negative);
}

std::size_t hash_of(Fraction f) {
    return mix(static_cast<std::size_t>(f.num),
               static_cast<std::uint64_t>(f.den));
}

std::size_t hash_of(const Canon& c) {
    std::size_t h =
        mix(mix(c.dimension.hash(), hash_of(c.magnitude)), hash_of(c.offset));
    return c.type == Canon::Type::plain
               ? h
               : mix(mix(h, hash_of(c.reference)),
                     static_cast<std::uint64_t>(c.type));
}

std::size_t hash_of(const Expression& e) {
    std::size_t h = mix(hash_of(e.coefficient), hash_of(e.shift));
    if (e.dated)
        h = mix(h, 1);
    for (const Factor& f : e.factors)
        h = mix(
            mix(h, reinterpret_cast<std::uintptr_t>(f.symbol)),
            (static_cast<std::uint64_t>(static_cast<std::uint32_t>(f.exp.num))
             << 32) |
                static_cast<std::uint32_t>(f.exp.den));
    return h;
}

/// Order of the factors in the canonical text.
bool before(const Symbol* a, const Symbol* b) {
    if (a == b)
        return false;
    int c = a->in_product.compare(b->in_product);
    return c != 0 ? c < 0 : std::less<const Symbol*>()(a, b);
}

/// One symbol, perhaps shifted: the only case in which degC and delta_degC
/// differ.
bool is_bare(const Expression& e) {
    return e.coefficient.is_one() && e.factors.size() == 1 &&
           e.factors[0].exp == Rational(1);
}

std::string_view shown(const Expression& e, const Factor& f) {
    return is_bare(e) ? std::string_view(f.symbol->text) : f.symbol->in_product;
}

std::string shown(const Expression& e, const Factor& f, const Format& format) {
    const Symbol& s = *f.symbol;
    std::string out(format.quote);
    if (s.reference) {
        Format inside = format;
        inside.quote = {};
        out += std::string(s.function) + "(re " +
               to_text(s.reference->expression, inside) + ")";
    } else {
        out += shown(e, f);
    }
    out += format.quote;
    return out;
}

// Literals and coefficients must be ordinary doubles, so that every text can be
// read back.
bool in_range(const Magnitude& m) {
    double v = std::fabs(to_double(m));
    return v >= 1e-307 && v <= std::numeric_limits<double>::max();
}

// ---- Text ----

/// The product of the powers as digits*10^n, if it is an integer that fits or a
/// finite decimal.
std::optional<Decimal> as_decimal(const PowerList& powers) {
    std::int64_t two = 0, five = 0;
    std::uint64_t digits = 1;
    auto times = [&](std::uint64_t f, std::int64_t n) {
        for (; n > 0; --n) {
            if (digits > std::numeric_limits<std::uint64_t>::max() / f)
                return false;
            digits *= f;
        }
        return true;
    };
    for (const Power& p : powers) {
        if (p.exp.den != 1 || is_constant(p.base))
            return std::nullopt;
        if (p.base == 2)
            two = p.exp.num;
        else if (p.base == 5)
            five = p.exp.num;
        else if (p.exp.num < 0 || !times(p.base, p.exp.num))
            return std::nullopt;
    }
    std::int64_t ten = std::min(two, five);
    if (ten > 400 || ten < -400 || !times(2, two - ten) ||
        !times(5, five - ten))
        return std::nullopt;
    return Decimal{Decimal::Status::ok, digits, static_cast<int>(ten)};
}

std::string exponent_text(Rational e) {
    std::string s = std::to_string(e.num);
    return e.den == 1 ? "^" + s : "^(" + s + "/" + std::to_string(e.den) + ")";
}

/// 1000, 0.3048, 1/3; as a product of prime powers if there is no shorter way.
std::string coefficient_text(const Magnitude& m) {
    const Coefficient c = coefficient_of(m);
    return c.below.empty() ? c.above : c.above + "/" + c.below;
}

/// The same before other factors: (1/3) m, which has a single reading.
std::string factor_text(const Magnitude& m, bool alone) {
    if (alone || coefficient_of(m).below.empty())
        return coefficient_text(m);
    Magnitude positive = m;
    positive.negative = false;
    return (m.negative ? "-(" : "(") + coefficient_text(positive) + ")";
}

std::string superscript(std::int32_t n) {
    static const char* digits[] = {"⁰", "¹", "²", "³", "⁴",
                                   "⁵", "⁶", "⁷", "⁸", "⁹"};
    std::string s;
    for (char c : std::to_string(n))
        s += c == '-' ? "⁻" : digits[c - '0'];
    return s;
}

std::string fraction_text(Fraction f) {
    Magnitude m =
        from_integer(static_cast<std::uint64_t>(f.num < 0 ? -f.num : f.num));
    m.negative = f.num < 0;
    return coefficient_text(
        *combine(m, from_integer(static_cast<std::uint64_t>(f.den)), -1));
}

}  // namespace

Coefficient coefficient_of(const Magnitude& m) {
    std::string s = m.negative ? "-" : "";
    if (auto d = as_decimal(m.powers))
        return {s + to_text(*d), ""};
    PowerList num, den, inverse;
    for (const Power& p : m.powers)
        inverse.push(p.base, *mul(p.exp, -1));
    for (const Power& p : m.powers) {
        if (p.exp.num > 0)
            num.push(p.base, p.exp);
        else
            den.push(p.base, *mul(p.exp, -1));
    }
    auto n = as_decimal(num), d = as_decimal(den);
    const std::string above = n ? to_text(*n) : "",
                      below = d ? to_text(*d) : "";
    // Each number must be readable, and not only the quotient.
    const bool fraction = n && d && in_range({num}) && in_range({den});
    // 1/1.73 rather than 100/173, but 2/3 rather than 1/1.5
    if (auto i = as_decimal(inverse)) {
        std::string whole = to_text(*i);
        if (!fraction || whole.size() < above.size() + below.size())
            return {s + "1", whole};
    }
    if (fraction)
        return {s + above, below};
    const char* sep = "";
    for (const Power& p : m.powers) {
        s += sep + std::to_string(p.base);
        if (p.exp != Rational(1))
            s += exponent_text(p.exp);
        sep = "*";
    }
    return {s, ""};
}

std::string to_text(const Expression& e, const Format& format) {
    // The number goes first, always before a space: 2 m/(3 s). Levels are
    // shorter as 1/3 lg(re W).
    Coefficient c = coefficient_of(e.coefficient);
    bool above = false;
    for (const Factor& f : e.factors)
        above = above || f.exp.num > 0;
    if (format.negative_exponents || e.is_point() || e.coefficient.negative)
        c = {factor_text(e.coefficient, e.factors.empty()), ""};
    const bool hidden = c.above == "1" && (above || c.below.empty());
    std::string out = hidden ? "" : c.above;
    std::string_view separator = hidden ? "" : format.separator;
    auto write = [&](const Factor& f, Rational exp) {
        out += separator;
        out += shown(e, f, format);
        if (exp != Rational(1)) {
            const char last = f.symbol->text.back();
            const bool joined = !format.caret && exp.den == 1 &&
                                !(exp.num > 0 && last >= '0' && last <= '9');
            if (format.unicode && exp.den == 1)
                out += superscript(exp.num);
            else
                out += exponent_text(exp).substr(joined ? 1 : 0);
        }
        separator = format.separator;
    };
    std::size_t below = c.below.empty() ? 0 : 1;
    for (const Factor& f : e.factors) {
        if (f.exp.num > 0)
            write(f, f.exp);
        else
            ++below;
    }
    if (below && format.negative_exponents) {
        for (const Factor& f : e.factors)
            if (f.exp.num < 0)
                write(f, f.exp);
    } else if (below) {
        if (out.empty())
            out = "1";
        out += below > 1 ? "/(" : "/";
        out += c.below;
        separator = c.below.empty() ? "" : format.separator;
        for (const Factor& f : e.factors)
            if (f.exp.num < 0)
                write(f, *mul(f.exp, -1));
        if (below > 1)
            out += ")";
    }
    if (out.empty())
        out = "1";
    if (e.dated)
        out += " since " + date_text(e.shift);
    else if (e.shift.num != 0)
        out += " @ " + fraction_text(e.shift);
    return out;
}

// ---- Expressions ----

bool SameCanon::operator()(const Canon* a, const Canon* b) const noexcept {
    return a->hash == b->hash && a->type == b->type && a->offset == b->offset &&
           a->reference == b->reference && a->magnitude == b->magnitude &&
           a->dimension == b->dimension;
}

bool same(const Expression& a, const Expression& b) noexcept {
    return a.shift == b.shift && a.dated == b.dated &&
           a.coefficient == b.coefficient &&
           std::equal(a.factors.begin(), a.factors.end(), b.factors.begin(),
                      b.factors.end(), [](const Factor& x, const Factor& y) {
                          return x.symbol == y.symbol && x.exp == y.exp;
                      });
}

bool SameNode::operator()(const NodeKey* a, const NodeKey* b) const noexcept {
    return a->hash == b->hash && same(a->expression, b->expression);
}

void to_difference(Expression& e) {
    e.shift = {};
    e.dated = false;
    if (e.factors.size() == 1)
        e.factors[0].symbol = e.factors[0].symbol->difference;
}

std::optional<Expression> combine(const Expression& a, const Expression& b,
                                  Rational k) {
    Expression out;
    if (!a.coefficient.is_one() || !b.coefficient.is_one()) {
        auto c = combine(a.coefficient, b.coefficient, k);
        if (!c)
            return std::nullopt;
        out.coefficient = std::move(*c);
    }
    out.factors.reserve(a.factors.size() + b.factors.size());
    auto i = a.factors.begin(), j = b.factors.begin();
    while (i != a.factors.end() || j != b.factors.end()) {
        const Symbol* x =
            i != a.factors.end() ? i->symbol->difference : nullptr;
        const Symbol* y =
            j != b.factors.end() ? j->symbol->difference : nullptr;
        if (!y || (x && before(x, y))) {
            out.factors.push_back({x, i++->exp});
            continue;
        }
        auto e = mul(j->exp, k);
        if (e && x == y)
            e = add(i++->exp, *e);
        if (!e)
            return std::nullopt;
        if (e->num != 0)
            out.factors.push_back({y, *e});
        ++j;
    }
    return out;
}

// ---- Interning ----

namespace {
std::uint64_t next_id() {
    static std::atomic<std::uint64_t> n{0};
    return ++n;
}
}  // namespace

SystemImpl::SystemImpl() : id(next_id()) {
    intern_base("logarithm", "ln(re 1)", false);  // number 0: ratio_base
}

Base SystemImpl::base(std::size_t index) const {
    std::shared_lock lock(lock_);
    return bases_[index];
}

bool SystemImpl::is_time(const Canon& c) const {
    return c.dimension.size() == 1 && c.dimension.begin()->exp == Rational(1) &&
           base(c.dimension.begin()->base).dimension == "time";
}

void SystemImpl::set_dimension(std::size_t base, const std::string& dimension) {
    std::unique_lock lock(lock_);
    bases_[base].dimension = dimension;
}

const Canon* SystemImpl::intern(Canon c) {
    c.hash = hash_of(c);
    {
        std::shared_lock lock(lock_);
        if (auto i = canon_table_.find(&c); i != canon_table_.end())
            return *i;
    }
    std::unique_lock lock(lock_);
    if (auto i = canon_table_.find(&c); i != canon_table_.end())
        return *i;
    for (const Power& p : c.dimension) {
        const Base& b = bases_[p.base];
        if (!b.dimensionless)
            c.reduced.push(p.base, p.exp);
    }
    c.ratio = !c.is_point() && c.reduced == PowerList(ratio_base, 1);
    canons_.push_back(std::move(c));
    canon_table_.insert(&canons_.back());
    return &canons_.back();
}

/// The symbol with that text and meaning. The first `hidden` characters are not
/// written next to other factors.
const Symbol* SystemImpl::add_symbol(Symbol s, std::size_t hidden) {
    std::unique_lock lock(lock_);
    auto [i, end] = symbol_table_.equal_range(s.text);
    for (; i != end; ++i)
        if (i->second->canon == s.canon)
            return i->second;
    symbols_.push_back(std::move(s));
    Symbol& stored = symbols_.back();
    if (!stored.difference)
        stored.difference = &stored;
    stored.in_product = stored.text;
    stored.in_product.remove_prefix(hidden);
    symbol_table_.emplace(stored.text, &stored);
    return &stored;
}

const Symbol* SystemImpl::intern_symbol(const std::string& text,
                                        const Canon* canon,
                                        const Symbol* difference) {
    if (canon->is_point() && !difference)
        difference = companion(text, *canon);
    return add_symbol({text, canon, difference, {}}, 0);
}

const Symbol* SystemImpl::companion(const std::string& text, const Canon& c) {
    const bool level = c.type == Canon::Type::level;
    Canon linear;
    linear.dimension = level ? PowerList(ratio_base, 1) : c.dimension;
    linear.magnitude = c.magnitude;
    // In a product, degC can only be the difference, but dBm is an error.
    return add_symbol(
        {std::string(delta) + text, intern(std::move(linear)), nullptr, {}},
        level ? 0 : delta.size());
}

const Symbol* SystemImpl::loose_symbol(const std::string& text,
                                       const Canon* canon) {
    const Symbol* difference =
        canon->is_point() ? companion(text, *canon) : nullptr;
    std::unique_lock lock(lock_);
    symbols_.push_back({text, canon, difference, {}});
    Symbol& stored = symbols_.back();
    if (!difference)
        stored.difference = &stored;
    stored.in_product = stored.text;
    return &stored;
}

Result<const Symbol*> SystemImpl::intern_logarithm(std::string_view function,
                                                   Expression reference) {
    if (reference.is_level())
        return error(Errc::level_in_operation,
                     "The reference of a logarithm cannot be another level.");
    // Also -2 degree_west, whose meaning is positive: the grammar has no sign
    // there
    const bool negative = reference.coefficient.negative;
    to_difference(reference);
    auto node = intern(std::move(reference));
    if (!node)
        return node.error();
    const Canon& quantity = *(*node)->canon;
    if (!quantity.dimension.empty() &&
        quantity.dimension.begin()->base == ratio_base)
        return error(
            Errc::level_in_operation,
            "The reference of a logarithm cannot be another logarithm.");
    if (negative || quantity.magnitude.negative)
        return error(Errc::level_in_operation,
                     "The reference of a logarithm must be positive.");
    Magnitude scale;
    if (function != "ln")
        scale.powers.push(function == "lg" ? ln10_base : ln2_base, 1);
    auto canon =
        level(quantity.dimension, quantity.magnitude, std::move(scale), {});
    if (!canon)
        return canon.error();
    Symbol s{std::string(function) + "(re " + (*node)->text + ")",
             intern(std::move(canon).value()),
             nullptr,
             {}};
    s.function = function;
    s.reference = *node;
    if (s.canon->is_point()) {
        auto one = intern_logarithm(function, Expression{});
        if (!one)
            return one;
        s.difference = *one;
    }
    return add_symbol(std::move(s), 0);
}

std::size_t SystemImpl::intern_base(const std::string& dimension,
                                    const std::string& symbol,
                                    bool dimensionless) {
    {
        std::shared_lock lock(lock_);
        for (std::size_t i = 0; i < bases_.size(); ++i)
            if (bases_[i].dimension == dimension &&
                bases_[i].symbol->text == symbol &&
                bases_[i].dimensionless == dimensionless)
                return i;
    }
    // The symbol needs a meaning, and the meaning needs the base: fill the
    // symbol in later. Only changes create bases, one at a time.
    std::unique_lock lock(lock_);
    std::size_t index = bases_.size();
    symbols_.push_back({symbol, nullptr, nullptr, {}});
    Symbol& s = symbols_.back();
    s.difference = &s;
    s.in_product = s.text;
    bases_.push_back({dimension, &s, dimensionless});
    lock.unlock();
    Canon c;
    c.dimension.push(index, 1);
    s.canon = intern(std::move(c));
    lock.lock();
    symbol_table_.emplace(s.text, &s);
    return index;
}

namespace {

/// exp(scale * shift), if it is a power of a rational number or of e. The scale
/// of lg and lb has ln(10) or ln(2) as a factor.
std::optional<Magnitude> exp_of(const Magnitude& scale, Fraction shift) {
    if (shift.num == 0)
        return Magnitude{};
    Magnitude rest;
    rest.negative = scale.negative;
    std::uint64_t base = e_base;
    for (const Power& p : scale.powers) {
        if (p.base != ln2_base && p.base != ln10_base) {
            rest.powers.push(p.base, p.exp);
            continue;
        }
        if (p.exp != Rational(1) || base != e_base)
            return std::nullopt;
        base = p.base;
    }
    auto factor = to_fraction(rest);
    auto product = factor ? mul(*factor, shift) : std::nullopt;
    auto exp =
        product ? make_rational(product->num, product->den) : std::nullopt;
    if (!exp)
        return std::nullopt;
    Magnitude m;
    m.powers.push(base == e_base ? e_base : 2, *exp);
    if (base == ln10_base)
        m.powers.push(5, *exp);
    return m;
}

}  // namespace

/// reference * exp(scale * (value + shift)). The shift becomes part of the
/// reference, so that equal meanings are equal. A ratio to 1 is not a level: it
/// has no zero of its own.
Result<Canon> SystemImpl::level(PowerList dimension, const Magnitude& reference,
                                Magnitude scale, Fraction shift) {
    Canon c;
    auto factor = exp_of(scale, shift);
    auto total = factor ? combine(reference, *factor) : std::nullopt;
    if (!total)
        return overflow_error();
    c.magnitude = std::move(scale);
    if (dimension.empty() && total->is_one()) {
        c.dimension.push(ratio_base, 1);
        return c;
    }
    c.type = Canon::Type::level;
    c.dimension = std::move(dimension);
    c.reference = std::move(*total);
    return c;
}

Result<const Canon*> SystemImpl::scaled(const Canon& from,
                                        const Magnitude& factor) {
    Canon c;
    c.type = from.type;
    c.dimension = from.dimension;
    c.reference = from.reference;
    c.offset = from.offset;
    auto m = combine(from.magnitude, factor);
    if (!m)
        return overflow_error();
    c.magnitude = std::move(*m);
    if (c.type == Canon::Type::plain && c.offset.num != 0) {
        auto inverse = to_fraction(*combine(Magnitude{}, factor, -1));
        auto offset = inverse ? mul(c.offset, *inverse) : std::nullopt;
        if (!offset)
            return overflow_error();
        c.offset = *offset;
    }
    return intern(std::move(c));
}

Result<const Canon*> SystemImpl::meaning(const Expression& e) {
    const bool shifted = e.dated || e.shift.num != 0;
    if (is_bare(e) && !shifted)
        return e.factors[0].symbol->canon;
    if (e.is_level()) {
        const Canon& from = *e.factors[0].symbol->canon;
        auto scale = combine(from.magnitude, e.coefficient);
        if (!scale)
            return overflow_error();
        auto c =
            level(from.dimension, from.reference, std::move(*scale), e.shift);
        if (!c)
            return c.error();
        return intern(std::move(c).value());
    }
    Canon c;
    c.magnitude = e.coefficient;
    for (const Factor& f : e.factors) {
        auto d = combine(c.dimension, f.symbol->canon->dimension, f.exp);
        auto m = combine(c.magnitude, f.symbol->canon->magnitude, f.exp);
        if (!d || !m)
            return overflow_error();
        c.dimension = std::move(*d);
        c.magnitude = std::move(*m);
    }
    if (e.dated) {
        c.type = Canon::Type::instant;
        c.offset = e.shift;
    } else if (e.is_point()) {
        if (auto quantity = logarithm_of(c)) {
            auto l = level(std::move(*quantity), {}, std::move(c.magnitude),
                           e.shift);
            if (!l)
                return l.error();
            return intern(std::move(l).value());
        }
        auto offset = add(e.shift, e.factors.size() == 1
                                       ? e.factors[0].symbol->canon->offset
                                       : Fraction{});
        if (!offset)
            return overflow_error();
        c.offset = *offset;
    }
    return intern(std::move(c));
}

/// For a multiple of ln(re 1), perhaps times radians: the dimension left.
std::optional<PowerList> SystemImpl::logarithm_of(const Canon& c) const {
    PowerList rest;
    if (c.dimension.empty() || c.dimension.begin()->base != ratio_base ||
        c.dimension.begin()->exp != Rational(1))
        return std::nullopt;
    for (const Power& p : c.dimension) {
        if (p.base == ratio_base)
            continue;
        if (!base(p.base).dimensionless)
            return std::nullopt;
        rest.push(p.base, p.exp);
    }
    return rest;
}

Result<const Node*> SystemImpl::intern(Expression e) {
    NodeKey key{std::move(e), 0};
    key.hash = hash_of(key.expression);
    {
        std::shared_lock lock(lock_);
        if (auto i = node_table_.find(&key); i != node_table_.end())
            return static_cast<const Node*>(*i);
    }
    Node n{};
    static_cast<NodeKey&>(n) = std::move(key);
    n.system = this;
    if (!in_range(n.expression.coefficient))
        return overflow_error();
    auto canon = meaning(n.expression);
    if (!canon)
        return canon.error();
    n.canon = *canon;
    if (n.expression.is_point()) {
        Expression d = n.expression;
        to_difference(d);
        auto difference = intern(std::move(d));
        if (!difference)
            return difference;
        n.difference = *difference;
    }
    n.text = to_text(n.expression, Format{});
    for (const Factor& f : n.expression.factors)
        n.terms.push_back({shown(n.expression, f), f.exp});

    std::unique_lock lock(lock_);
    if (auto i = node_table_.find(&n); i != node_table_.end())
        return static_cast<const Node*>(*i);
    nodes_.push_back(std::move(n));
    Node& stored = nodes_.back();
    if (!stored.difference)
        stored.difference = &stored;
    node_table_.insert(&stored);
    return &stored;
}

}  // namespace udu::detail
