// Operations on units and on vectors with a single unit.
#include "session.h"

using namespace Rcpp;
using udu::Unit;
using units::key;
using units::unit_of;
using units::value;

// ---- Reading and writing ----

// [[Rcpp::export(rng=false)]]
CharacterVector ud_unit(RObject x, bool symbols = false) {
  const Unit u = unit_of(x);
  return key(symbols ? with_symbols(u) : u);
}

// [[Rcpp::export(rng=false)]]
bool ud_is_parseable(String x) {
  return bool(units::find(x));
}

// [[Rcpp::export(rng=false)]]
CharacterVector ud_label(RObject x, bool neg_power, bool escape,
                         std::string prod_sep, std::string plot_sep,
                         std::string unitless, std::string style) {
  auto styled = [&](Unit u) {
    return style == "names"     ? with_names(u)
           : style == "symbols" ? with_symbols(u)
                                : u;
  };
  const std::string separator = prod_sep + plot_sep;
  const udu::Format format = {.negative_exponents = neg_power,
                              .separator = separator,
                              .caret = prod_sep != " ",
                              .quote = escape ? "`" : "",
                              .one = unitless};
  if (!is<CharacterVector>(x))
    return units::strings({styled(unit_of(x)).str(format)});
  const CharacterVector text(x);
  const CharacterVector distinct = unique(text);
  CharacterVector labels = clone(distinct);
  for (R_xlen_t i = 0; i < distinct.size(); ++i)
    if (Unit u = units::find(distinct[i]))
      labels[i] = String(styled(u).str(format));
  const IntegerVector position = match(text, distinct);
  return labels[position - 1];
}

/// The symbols above and below the fraction line, repeated as many times as
/// their exponent says.
// [[Rcpp::export(rng=false)]]
List ud_parts(RObject x) {
  if (units::is_string(x)) {
    const CharacterVector text(x);
    if (!units::find(text[0]))
      return List::create(_["numerator"] = CharacterVector::create(text[0]),
                          _["denominator"] = CharacterVector());
  }
  Unit u = unit_of(x);
  std::vector<std::string> parts[2];
  if (u.kind() != udu::Kind::linear) {
    parts[0].push_back(u.str());
  } else {
    const udu::Coefficient c = u.coefficient();
    if (c.above != "1")
      parts[0].push_back(c.above);
    if (!c.below.empty())
      parts[1].push_back(c.below);
    for (const udu::Term& t : u.terms()) {
      const auto [exponent, root] = t.exponent;
      const int n = std::abs(exponent);
      std::string s(t.symbol);
      if (root != 1)
        s += "^(" + std::to_string(n) + "/" + std::to_string(root) + ")";
      auto& to = parts[exponent < 0];
      to.insert(to.end(), root == 1 ? n : 1, s);
    }
  }
  return List::create(_["numerator"] = units::strings(parts[0]),
                      _["denominator"] = units::strings(parts[1]));
}

// ---- Algebra ----

/// An operand in another unit. Classes that extend units may have more to
/// convert than the numbers, such as uncertainties: their method does it.
static RObject operand(const RObject& x, const udu::Converter& c, Unit to) {
  if (c.is_identity() || Rf_xlength(x.attr("class")) == 1)
    return units::convert(x, c);
  const Function set = Environment::base_env()["units<-"];
  return set(x, key(to));
}

/// What is needed to compute `e1 op e2`: both operands, converted, and the
/// unit of the result (null for comparisons).
// [[Rcpp::export(rng=false)]]
List ud_ops(RObject e1, RObject e2, std::string op, bool simplify) {
  Unit a = units::units_of(e1), b = units::units_of(e2);
  if (op == "*" || op == "/") {
    const Unit full = value(op == "/" ? try_divide(a, b) : try_multiply(a, b));
    const Unit u = simplify ? udu::simplify(full) : full;
    List out = List::create(units::convert(e1, value(try_converter(full, u))),
                            e2, key(u));
    if (const Unit point = units::scaled_point(a, b))
      out.attr("point") = key(point);
    return out;
  }
  const udu::Combined c = value(try_combine(a, b, units::operation(op)));
  RObject unit;
  if (c.unit)
    unit = key(c.unit);
  // If a unit has its own zero and the other does not, the latter is converted
  // as a difference: degC + K.
  const bool absolute = !c.unit || b.kind() != udu::Kind::linear;
  return List::create(operand(e1, c.left, b.difference()),
                      operand(e2, c.right, absolute ? a : a.difference()),
                      unit);
}

// [[Rcpp::export(rng=false)]]
CharacterVector ud_pow(RObject unit, double exponent) {
  return key(value(try_pow(unit_of(unit), exponent)));
}

// [[Rcpp::export(rng=false)]]
List ud_simplify(RObject unit) {
  const Unit u = unit_of(unit), simple = udu::simplify(u);
  return List::create(_["factor"] = value(try_converter(u, simple))(1),
                      _["unit"] = key(simple));
}

/// A unit with its own zero: degC, dBm, days since 1970-01-01.
// [[Rcpp::export(rng=false)]]
bool ud_is_point(RObject unit) {
  return unit_of(unit).kind() != udu::Kind::linear;
}

// [[Rcpp::export(rng=false)]]
CharacterVector ud_difference(RObject unit) {
  return key(unit_of(unit).difference());
}

/// Unit of the logarithm of a quantity.
// [[Rcpp::export(rng=false)]]
CharacterVector ud_log(RObject unit, double base) {
  return key(value(try_log(unit_of(unit), base)));
}

/// For base^x: the unit of the result and the number that multiplies it.
// [[Rcpp::export(rng=false)]]
List ud_exp(RObject unit, double base) {
  const Unit u = unit_of(unit), quantity = value(try_exp(u, base));
  return List::create(_["factor"] = value(try_converter(u, quantity))(0),
                      _["unit"] = key(quantity));
}

/// In base units, or a named one such as J if `simplify`.
// [[Rcpp::export(rng=false)]]
CharacterVector ud_base(RObject unit, bool simplify, bool keep_fraction) {
  Unit u = unit_of(unit);
  auto base = [&](Unit x) {
    return simplify ? named(x.base()) : x.base();
  };
  if (!keep_fraction || u.kind() != udu::Kind::linear)
    return key(base(u));
  return key(value(try_divide(base(u.numerator()), base(u.denominator()))));
}

// ---- Conversion ----

// [[Rcpp::export(rng=false)]]
RObject ud_convert_to(RObject x, RObject from, RObject to) {
  return units::convert(x, value(try_converter(unit_of(from), unit_of(to))));
}
