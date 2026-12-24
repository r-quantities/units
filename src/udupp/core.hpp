// Units as interned immutable nodes, and the algebra over them.
#pragma once

#include "exact.hpp"

#include <atomic>
#include <deque>
#include <memory>
#include <mutex>
#include <shared_mutex>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace udu::detail {

class Registry;

constexpr std::string_view delta =
    "delta_";  ///< names the difference of a unit with offset

/// Index of the base unit ln(re 1), the natural logarithm of a ratio. Every
/// system has it, and dB is 0.1*ln(10) times this unit.
constexpr std::uint64_t ratio_base = 0;

/// What a unit means. One per system and meaning: equal pointers, equivalent
/// units. A value v stands for this quantity in base units:
///   plain    magnitude * (v + offset)
///   level    reference * exp(magnitude * v)
///   instant  magnitude * v + offset, in seconds since 1970-01-01
struct Canon {
    enum class Type : std::uint8_t {
        plain,
        level,
        instant
    } type = Type::plain;
    PowerList dimension;  ///< bases are indices into SystemImpl::bases
    Magnitude magnitude;
    Fraction offset;
    Magnitude reference;  ///< of levels: positive

    bool is_point() const { return type != Type::plain || offset.num != 0; }

    // Derived from the above
    PowerList reduced;   ///< dimension without the dimensionless bases (radian)
    bool ratio = false;  ///< dB: converts like a level whose reference is 1
    std::size_t hash = 0;
};

struct Node;

/// An identifier with the meaning it had when it was read, or a logarithm.
struct Symbol {
    std::string text;  ///< as written: km, metres, delta_degC
    const Canon* canon;
    const Symbol* difference;  ///< itself unless it is a point
    std::string_view
        in_product;  ///< delta_degC is written degC next to other factors
    /// For lg(re 1 mW): lg and 1 mW.
    std::string_view function = {};
    const Node* reference = nullptr;

    bool is_level() const { return canon->type == Canon::Type::level; }
};

/// The unit at the start of a word. What is left can only be digits: an
/// exponent.
struct Word {
    const Symbol* symbol;
    std::size_t length;
};

struct Factor {
    const Symbol* symbol;
    Rational exp;
};

/// coefficient * factors [@ shift | since shift]. Factors are sorted by text
/// and linear, except for a single point (degC) or a level times a number.
struct Expression {
    Magnitude coefficient;
    std::vector<Factor> factors;
    Fraction shift;
    bool dated = false;  ///< the shift is a date: seconds since 1970-01-01

    bool is_point() const {
        return dated || shift.num != 0 ||
               (factors.size() == 1 &&
                factors[0].symbol->difference != factors[0].symbol);
    }

    bool is_level() const {
        return factors.size() == 1 && factors[0].symbol->is_level();
    }
};

struct SystemImpl;

struct NodeKey {
    Expression expression;
    std::size_t hash;
};

struct Node : NodeKey {
    SystemImpl* system;
    const Canon* canon;
    const Node* difference;
    std::vector<Term> terms;
    std::string text;  ///< canonical
};

struct Base {
    std::string dimension;
    const Symbol* symbol;
    bool dimensionless;
};

template <class T>
struct ByHash {
    std::size_t operator()(const T* p) const noexcept { return p->hash; }
};

struct SameCanon {
    bool operator()(const Canon* a, const Canon* b) const noexcept;
};

struct SameNode {
    bool operator()(const NodeKey* a, const NodeKey* b) const noexcept;
};

bool same(const Expression&, const Expression&) noexcept;

/// Expression algebra. The results are not points: products use differences.
void to_difference(Expression&);
/// a * b^k. Fails on overflow and on fractional powers of negative numbers.
std::optional<Expression> combine(const Expression& a, const Expression& b,
                                  Rational k);
std::string to_text(const Expression&, const Format&);
Coefficient coefficient_of(const Magnitude&);

/// Owns every node. Nothing is ever removed, so pointers live as long as the
/// system.
struct SystemImpl {
    SystemImpl();
    ~SystemImpl();
    SystemImpl(const SystemImpl&) = delete;
    SystemImpl& operator=(const SystemImpl&) = delete;

    // Interning. Thread-safe.
    Result<const Node*> intern(Expression);
    const Canon* intern(Canon);
    /// The difference of a point is "delta_" and its text unless given.
    const Symbol* intern_symbol(const std::string& text, const Canon*,
                                const Symbol* difference = nullptr);
    /// Not found by later calls: for definitions, which are read before the
    /// differences of the levels can be named.
    const Symbol* loose_symbol(const std::string& text, const Canon*);
    /// lg(re reference), and the same for ln and lb.
    Result<const Symbol*> intern_logarithm(std::string_view function,
                                           Expression reference);
    /// The same unit times a number: what a prefix does.
    Result<const Canon*> scaled(const Canon&, const Magnitude&);
    std::size_t intern_base(const std::string& dimension,
                            const std::string& symbol, bool dimensionless);
    Base base(std::size_t index) const;
    void set_dimension(std::size_t base, const std::string& dimension);
    /// Meaning of an expression, or an overflow error.
    Result<const Canon*> meaning(const Expression&);
    bool is_time(const Canon&) const;

    const std::uint64_t id;  ///< never reused, unlike addresses

    std::atomic<int> new_dimensions{0};  ///< to name them

    // Registry: replaced as a whole. The lock also protects the text cache.
    std::mutex editing;  ///< one change at a time; protects the two pools
    std::deque<Entry> entry_pool;
    std::deque<Prefix> prefix_pool;
    mutable std::shared_mutex registry_lock;
    std::shared_ptr<const Registry> registry;
    std::unordered_map<std::string, const Node*> cache[2];  ///< [strict]
    std::unordered_map<std::string, Word> word_cache;

private:
    const Symbol* add_symbol(Symbol, std::size_t hidden);
    const Symbol* companion(const std::string& text, const Canon&);
    static Result<Canon> level(PowerList dimension, const Magnitude& reference,
                               Magnitude scale, Fraction shift);
    std::optional<PowerList> logarithm_of(const Canon&) const;

    mutable std::shared_mutex lock_;
    std::deque<Canon> canons_;
    std::deque<Symbol> symbols_;
    std::deque<Node> nodes_;
    std::deque<Base> bases_;
    std::unordered_set<const Canon*, ByHash<Canon>, SameCanon> canon_table_;
    std::unordered_multimap<std::string_view, const Symbol*> symbol_table_;
    std::unordered_set<const NodeKey*, ByHash<NodeKey>, SameNode>
        node_table_;  ///< all are Nodes
};

/// The only door to the private members of the public classes.
struct Access {
    static const Node* node(Unit u) { return u.node_; }

    static Unit unit(const Node* n) {
        Unit u;
        u.node_ = n;
        return u;
    }

    static Result<Converter> converter(Unit from, Unit to, ConvertOptions);
};

/// Whether two units can be used together.
std::optional<Error> check(Unit, Unit);
Error null_unit();
std::size_t slot_of(const Node* a, const Node* b, std::int32_t k);

inline Error error(Errc code, std::string message, std::size_t position = 0,
                   std::size_t length = 0) {
    return Error{code, std::move(message), position, length, ""};
}

inline Error overflow_error() {
    return error(Errc::overflow,
                 "The result is out of the range of exact arithmetic.");
}

}  // namespace udu::detail
