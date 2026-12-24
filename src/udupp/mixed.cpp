// Arrays with one unit per element.
#include "core.hpp"

#include <limits>

namespace udu {

using detail::Access;
using detail::Node;

namespace {

constexpr double nan = std::numeric_limits<double>::quiet_NaN();
constexpr std::size_t missing = static_cast<std::size_t>(-1);

/// Position in the list of units, or `missing`.
std::size_t unit_of(const Mixed& m, std::size_t i) {
    const std::int64_t k = std::int64_t{m.ids[i]} - m.first_id;
    return k >= 0 && static_cast<std::uint64_t>(k) < m.units.size() &&
                   m.units[static_cast<std::size_t>(k)]
               ? static_cast<std::size_t>(k)
               : missing;
}

template <class... Sizes>
std::optional<Error> check_sizes(std::size_t n, Sizes... sizes) {
    if (((sizes == n) && ...))
        return std::nullopt;
    return detail::error(Errc::size_mismatch,
                         "The arrays have different sizes.");
}

/// What is known about each pair of units. A full table if it is small for the
/// number of elements, and a sparse one otherwise.
template <class T>
class Pairs {
public:
    Pairs(std::size_t rows, std::size_t columns, std::size_t elements)
        : columns_(columns) {
        const std::size_t most = std::max<std::size_t>(1024, 2 * elements);
        dense_ = columns == 0 || rows <= most / columns;
        if (dense_)
            table_.resize(rows * columns);
    }

    /// Null the first time.
    std::unique_ptr<T>& at(std::size_t row, std::size_t column) {
        const std::size_t k = row * columns_ + column;
        return dense_ ? table_[k] : map_[k];
    }

private:
    std::size_t columns_;
    bool dense_;
    std::vector<std::unique_ptr<T>> table_;
    std::unordered_map<std::size_t, std::unique_ptr<T>> map_;
};

/// The distinct units of a result, in order of appearance.
class Units {
public:
    explicit Units(std::int32_t first_id) : first_id_(first_id) {}

    /// Null if there are too many for the type of the ids.
    std::optional<std::int32_t> id(Unit u) {
        auto [i, added] = index_.try_emplace(Access::node(u), units.size());
        if (added)
            units.push_back(u);
        const std::int64_t id =
            first_id_ + static_cast<std::int64_t>(i->second);
        if (id > std::numeric_limits<std::int32_t>::max())
            return std::nullopt;
        return static_cast<std::int32_t>(id);
    }

    std::vector<Unit> units;

private:
    std::int32_t first_id_;
    std::unordered_map<const Node*, std::size_t> index_;
};

struct Pair {
    Converter left, right;
    std::int32_t id = missing_id;
};

/// Runs `make` once per distinct pair of units, and `each` for every element,
/// with null if a unit is missing.
template <class Make, class Each>
std::optional<Error> for_each(const Mixed& a, const Mixed& b, Make make,
                              Each each) {
    const std::size_t n = a.values.size();
    Pairs<Pair> pairs(a.units.size(), b.units.size(), n);
    for (std::size_t i = 0; i < n; ++i) {
        const std::size_t x = unit_of(a, i), y = unit_of(b, i);
        if (x == missing || y == missing) {
            each(i, nullptr);
            continue;
        }
        std::unique_ptr<Pair>& pair = pairs.at(x, y);
        if (!pair) {
            auto made = std::make_unique<Pair>();
            if (std::optional<Error> e = make(a.units[x], b.units[y], *made))
                return e;
            pair = std::move(made);
        }
        each(i, pair.get());
    }
    return std::nullopt;
}

Error too_many() {
    return detail::error(Errc::overflow, "There are too many distinct units.");
}

template <class Algebra, class Arithmetic>
Result<std::vector<Unit>> product(const Mixed& a, const Mixed& b,
                                  std::span<double> out,
                                  std::span<std::int32_t> out_ids,
                                  Algebra algebra, Arithmetic arithmetic) {
    if (auto e = check_sizes(a.values.size(), a.ids.size(), b.values.size(),
                             b.ids.size(), out.size(), out_ids.size()))
        return *e;
    Units units(a.first_id);
    auto e = for_each(
        a, b,
        [&](Unit x, Unit y, Pair& p) -> std::optional<Error> {
            auto u = algebra(x, y);
            if (!u)
                return u.error();
            auto id = units.id(*u);
            if (!id)
                return too_many();
            p.id = *id;
            return std::nullopt;
        },
        [&](std::size_t i, const Pair* p) {
            out[i] = p ? arithmetic(a.values[i], b.values[i]) : nan;
            out_ids[i] = p ? p->id : missing_id;
        });
    if (e)
        return *e;
    return std::move(units.units);
}

}  // namespace

Result<std::monostate> try_convert(const Mixed& m, Unit target,
                                   std::span<double> out,
                                   ConvertOptions options) {
    if (auto e = check_sizes(m.values.size(), m.ids.size(), out.size()))
        return *e;
    if (!target)
        return detail::null_unit();
    std::vector<std::optional<Converter>> converters(m.units.size());
    for (std::size_t i = 0; i < out.size(); ++i) {
        const std::size_t k = unit_of(m, i);
        if (k == missing) {
            out[i] = nan;
            continue;
        }
        if (!converters[k]) {
            auto c = try_converter(m.units[k], target, options);
            if (!c)
                return c.error();
            converters[k] = *c;
        }
        out[i] = (*converters[k])(m.values[i]);
    }
    return std::monostate{};
}

Result<std::monostate> try_convert(const Mixed& m, const Mixed& target,
                                   std::span<double> out,
                                   ConvertOptions options) {
    if (auto e = check_sizes(m.values.size(), m.ids.size(), target.ids.size(),
                             out.size()))
        return *e;
    auto e = for_each(
        m, target,
        [&](Unit from, Unit to, Pair& p) -> std::optional<Error> {
            auto c = try_converter(from, to, options);
            if (!c)
                return c.error();
            p.left = *c;
            return std::nullopt;
        },
        [&](std::size_t i, const Pair* p) {
            out[i] = p ? p->left(m.values[i]) : nan;
        });
    if (e)
        return *e;
    return std::monostate{};
}

std::vector<Unit> normalize(std::span<std::int32_t> ids,
                            std::span<const Unit> units,
                            std::int32_t first_id) {
    const Mixed m{{}, {ids.data(), ids.size()}, units, first_id};
    Units used(first_id);
    std::vector<std::int32_t> place(units.size(), missing_id);
    for (std::size_t i = 0; i < ids.size(); ++i) {
        const std::size_t k = unit_of(m, i);
        if (k != missing && place[k] == missing_id)
            place[k] = *used.id(units[k]);  // not more than the given ones
        ids[i] = k == missing ? missing_id : place[k];
    }
    return std::move(used.units);
}

Result<std::vector<Unit>> try_multiply(const Mixed& a, const Mixed& b,
                                       std::span<double> out,
                                       std::span<std::int32_t> out_ids) {
    return product(
        a, b, out, out_ids, [](Unit x, Unit y) { return try_multiply(x, y); },
        [](double x, double y) { return x * y; });
}

Result<std::vector<Unit>> try_divide(const Mixed& a, const Mixed& b,
                                     std::span<double> out,
                                     std::span<std::int32_t> out_ids) {
    return product(
        a, b, out, out_ids, [](Unit x, Unit y) { return try_divide(x, y); },
        [](double x, double y) { return x / y; });
}

Result<std::vector<Unit>> try_combine(const Mixed& a, const Mixed& b,
                                      Operation op, std::span<double> out_left,
                                      std::span<double> out_right,
                                      std::span<std::int32_t> out_ids) {
    const std::size_t n = a.values.size();
    const bool has_ids = op != Operation::compare || out_ids.size() != 0;
    if (auto e = check_sizes(n, a.ids.size(), b.values.size(), b.ids.size(),
                             out_left.size(), out_right.size(),
                             has_ids ? out_ids.size() : n))
        return *e;
    Units units(a.first_id);
    auto e = for_each(
        a, b,
        [&](Unit x, Unit y, Pair& p) -> std::optional<Error> {
            auto c = try_combine(x, y, op);
            if (!c)
                return c.error();
            p.left = c->left;
            p.right = c->right;
            if (!c->unit)
                return std::nullopt;
            auto id = units.id(c->unit);
            if (!id)
                return too_many();
            p.id = *id;
            return std::nullopt;
        },
        [&](std::size_t i, const Pair* p) {
            const double x = a.values[i], y = b.values[i];
            out_left[i] = p ? p->left(x) : nan;
            out_right[i] = p ? p->right(y) : nan;
            if (has_ids)
                out_ids[i] = p ? p->id : missing_id;
        });
    if (e)
        return *e;
    return std::move(units.units);
}

}  // namespace udu
