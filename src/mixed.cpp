// Vectors with one unit per element: values, the position of the unit of each
// one, and the distinct units, like a factor.
#include "session.h"

#include <algorithm>

using namespace Rcpp;
using udu::Unit;
using units::span;
using units::value;

namespace {

/// Without copies if the size is the same.
template <class V>
V recycled(const V& x, R_xlen_t n) {
  return x.size() == n ? x : V(rep_len(x, n));
}

struct Operand {
  NumericVector values;
  IntegerVector ids;
  std::vector<Unit> units;

  udu::Mixed view() { return {span(values), span(ids), units, 1}; }
};

R_xlen_t common_size(R_xlen_t a, R_xlen_t b) {
  if (a && b && std::max(a, b) % std::min(a, b))
    units::warn(
        "longer object length is not a multiple of shorter object length");
  return a == 0 || b == 0 ? 0 : std::max(a, b);
}

std::vector<Unit> units_from(const CharacterVector& x, bool symbols = false) {
  std::vector<Unit> out;
  for (const auto& text : x)
    if (CharacterVector::is_na(text))
      out.push_back(Unit());
    else
      out.push_back(symbols ? with_symbols(units::read(text))
                            : units::read(text));
  return out;
}

/// Mixed, with a single unit or without units, repeated up to size `n`.
Operand operand(const NumericVector& x, R_xlen_t n) {
  if (!x.inherits("mixed_units"))
    return {recycled(x, n), IntegerVector(n, 1), {units::units_of(x)}};
  const RObject units = x.attr("units"), id = x.attr("index");
  if (!is<CharacterVector>(units) || !is<IntegerVector>(id) ||
      as<IntegerVector>(id).size() != x.size())
    units::raise("this object with mixed units is not valid");
  return {recycled(x, n), recycled(as<IntegerVector>(id), n),
          units_from(as<CharacterVector>(units))};
}

/// Units from text, one per element, repeated up to size `n`.
Operand typed(const CharacterVector& x, R_xlen_t n) {
  const CharacterVector distinct = unique(x);
  return {{},
          recycled(IntegerVector(match(x, distinct)), n),
          units_from(distinct, true)};
}

/// Always in the same form, so that identical() works. Modifies the arguments.
NumericVector mixed(NumericVector values, IntegerVector ids,
                    std::vector<Unit> units) {
  units = udu::normalize(span(ids), units, 1);
  CharacterVector text(units.size());
  for (std::size_t i = 0; i < units.size(); ++i)
    text[i] = String(units[i].str());
  for (R_xlen_t i = 0; i < ids.size(); ++i)
    if (ids[i] == NA_INTEGER)
      values[i] = NA_REAL;
  values.attr("units") = text;
  values.attr("index") = ids;
  values.attr("class") = "mixed_units";
  return values;
}

/// The unit of units::scaled_point() for the first element that has one, and
/// that of its result. `ids` and `units` are those of the results.
std::pair<Unit, Unit> scaled_point(const Operand& a, const Operand& b,
                                   const IntegerVector& ids,
                                   const std::vector<Unit>& units) {
  // For each pair of units, because there are few of them
  std::vector<Unit> points;
  bool any = false;
  for (Unit u : a.units)
    for (Unit v : b.units) {
      points.push_back(units::scaled_point(u, v));
      any = any || points.back();
    }
  for (R_xlen_t i = 0; any && i < ids.size(); ++i) {
    if (ids[i] == NA_INTEGER)
      continue;
    const std::size_t pair =
        (a.ids[i] - 1) * b.units.size() + (b.ids[i] - 1);
    if (points[pair])
      return {points[pair], units[ids[i] - 1]};
  }
  return {};
}

}  // namespace

// [[Rcpp::export(rng=false)]]
NumericVector ud_mixed(NumericVector x, CharacterVector units) {
  const R_xlen_t n = common_size(x.size(), units.size());
  Operand u = typed(units, n);
  return mixed(rep_len(x, n), u.ids, u.units);
}

/// From its parts, in any form.
// [[Rcpp::export(rng=false)]]
NumericVector ud_mixed_make(NumericVector x, IntegerVector id,
                            CharacterVector units) {
  if (x.size() != id.size())
    units::raise("the values and the units have different sizes");
  return mixed(rep_len(x, x.size()), clone(id), units_from(units));
}

// [[Rcpp::export(rng=false)]]
RObject ud_mixed_ops(NumericVector e1, NumericVector e2, std::string op,
                     bool simplify) {
  const R_xlen_t n = common_size(e1.size(), e2.size());
  Operand a = operand(e1, n), b = operand(e2, n);
  NumericVector out(n);
  IntegerVector ids(n);
  if (op == "*" || op == "/") {
    std::vector<Unit> list =
        value(op == "*" ? try_multiply(a.view(), b.view(), span(out), span(ids))
                        : try_divide(a.view(), b.view(), span(out), span(ids)));
    if (simplify) {
      const std::vector<Unit> full = list;
      for (Unit& u : list)
        u = udu::simplify(u);
      value(udu::try_convert({span(out), span(ids), full, 1},
                             {span(out), span(ids), list, 1}, span(out)));
    }
    const auto [point, result] = scaled_point(a, b, ids, list);
    out = mixed(out, ids, list);
    if (point) {
      out.attr("point") = units::key(point);
      out.attr("result") = units::key(result);
    }
    return out;
  }
  NumericVector right(n);
  const std::vector<Unit> list = value(
      try_combine(a.view(), b.view(), units::operation(op), span(out),
                  span(right), span(ids)));
  if (op == "+")
    return mixed(out + right, ids, list);
  if (op == "-")
    return mixed(out - right, ids, list);
  return op == "=="   ? LogicalVector(out == right)
         : op == "!=" ? LogicalVector(out != right)
         : op == "<"  ? LogicalVector(out < right)
         : op == ">"  ? LogicalVector(out > right)
         : op == "<=" ? LogicalVector(out <= right)
                      : LogicalVector(out >= right);
}

/// Each element to its own unit. `x` may have one unit or many.
// [[Rcpp::export(rng=false)]]
NumericVector ud_mixed_convert(NumericVector x, CharacterVector units) {
  const R_xlen_t n = x.size();
  if (n && (units.size() == 0 || n % units.size()))
    units::raise(tfm::format("%i units cannot be given to %i values",
                             units.size(), n));
  Operand from = operand(x, n), to = typed(units, n);
  NumericVector out(n);
  value(try_convert(from.view(), to.view(), span(out)));
  return mixed(out, to.ids, to.units);
}

/// Without units: from and to are text, one per element.
// [[Rcpp::export(rng=false)]]
NumericVector ud_convert_text(NumericVector x, CharacterVector from,
                              CharacterVector to) {
  // The usual case does not need one unit per element
  if (units::is_string(from) && units::is_string(to)) {
    const Unit a = units_from(from, true)[0], b = units_from(to, true)[0];
    return as<NumericVector>(units::convert(x, value(try_converter(a, b))));
  }
  const R_xlen_t n = x.size() && from.size() && to.size()
                         ? std::max({x.size(), from.size(), to.size()})
                         : 0;
  Operand a = typed(from, n), b = typed(to, n);
  a.values = recycled(x, n);
  NumericVector out(n);
  value(try_convert(a.view(), b.view(), span(out)));
  for (R_xlen_t i = 0; i < n; ++i)
    if (CharacterVector::is_na(from[i % from.size()]) ||
        CharacterVector::is_na(to[i % to.size()]))
      out[i] = NA_REAL;
  return out;
}

// [[Rcpp::export(rng=false)]]
LogicalVector ud_convertible_text(CharacterVector from, CharacterVector to) {
  const R_xlen_t n =
      from.size() && to.size() ? std::max(from.size(), to.size()) : 0;
  // Each distinct text is read once. Those that are not units are null
  const CharacterVector a = unique(from), b = unique(to);
  const IntegerVector i = match(from, a), j = match(to, b);
  std::vector<Unit> x(a.size()), y(b.size());
  std::transform(a.begin(), a.end(), x.begin(), units::find);
  std::transform(b.begin(), b.end(), y.begin(), units::find);
  LogicalVector out(n);
  for (R_xlen_t k = 0; k < n; ++k)
    out[k] = relation(x[i[k % i.size()] - 1], y[j[k % j.size()] - 1]) ==
             udu::Relation::same_dimension;
  return out;
}
