#include <Rcpp.h>
#include <Rversion.h>
#include <algorithm>
#include <climits>
#include <initializer_list>
#include <string>
#include <unordered_map>
#include <vector>

using namespace Rcpp;

namespace {

// Whether all attributes of x are among `allowed` (none by default).
bool only_attributes(const RObject &x, std::initializer_list<std::string> allowed = {}) {
  for (const std::string &name : x.attributeNames())
    if (std::find(allowed.begin(), allowed.end(), name) == allowed.end())
      return false;
  return true;
}

// Number of attributes of x, without allocating their names. Used in the
// per-element loops, where RObject::attributeNames() would dominate the cost.
R_xlen_t attribute_count(SEXP x) {
#if R_VERSION >= R_Version(4, 6, 0)
  return R_getAttribCount(x);
#else
  // ATTRIB() is part of the API before R 4.6.
  return Rf_xlength(ATTRIB(x));
#endif
}

// Whether `x` is a non-NA plain character vector of length n.
bool plain_strings(const RObject &x, R_xlen_t n) {
  if (!is<CharacterVector>(x) || !only_attributes(x)) return false;
  CharacterVector v(x);
  return v.size() == n && !is_true(any(is_na(v)));
}

// Whether the class attribute of x is exactly `name`, with no subclasses.
bool exact_class(const RObject &x, const char *name) {
  if (x.isS4() || !x.hasAttribute("class")) return false;
  RObject cls = x.attr("class");
  return plain_strings(cls, 1) && as<std::string>(cls) == name;
}

// Append numerator or denominator terms to a key that is unambiguous for any
// token content: each token is length-prefixed and tagged with its encoding.
bool append_terms(std::string &key, const RObject &terms) {
  if (!is<CharacterVector>(terms) || !only_attributes(terms)) return false;
  CharacterVector v(terms);
  key += std::to_string(v.size()) + ":";
  for (R_xlen_t j = 0; j < v.size(); ++j) {
    if (CharacterVector::is_na(v[j])) return false;
    String token(v[j]);
    std::string text(token.get_cstring());
    key += std::to_string(token.get_encoding()) + ":" +
      std::to_string(text.size()) + ":" + text;
  }
  return true;
}

// Key for a plain `symbolic_units` object, or "" if it is anything else.
std::string unit_key(const RObject &u) {
  if (!is<List>(u) || !exact_class(u, "symbolic_units") ||
      !only_attributes(u, {"names", "class"})) return "";
  List l(u);
  if (l.size() != 2) return "";
  RObject names = u.attr("names");
  if (!plain_strings(names, 2)) return "";
  CharacterVector nm(names);
  if (as<std::string>(nm[0]) != "numerator" ||
      as<std::string>(nm[1]) != "denominator") return "";
  std::string key;
  if (!append_terms(key, l[0])) return "";
  key += "/";
  if (!append_terms(key, l[1])) return "";
  return key;
}

} // namespace

// Split a list of plain double `units` scalars into their values, an id per
// element and one unit per id. Elements sharing the same unit object, or
// structurally identical units, get the same id. Only the call's own lookups
// are kept: nothing is cached or modified. NULL means that some element is not
// a plain double `units` scalar and the caller must use the element-wise path.
// [[Rcpp::export(rng=false)]]
SEXP mixed_prepare(List x) {
  R_xlen_t n = x.size();
  if (n > INT_MAX) return R_NilValue;
  NumericVector values(n);
  IntegerVector id(n);
  std::vector<RObject> units;
  std::unordered_map<SEXP, int> by_object;
  std::unordered_map<std::string, int> by_key;
  // Per-element work uses plain SEXP reads: RObject protection and attribute
  // name vectors would cost more than everything else here. Validation of
  // class and unit objects goes through Rcpp, once per distinct object.
  SEXP units_symbol = Symbol("units");
  SEXP valid_class = R_NilValue;
  for (R_xlen_t i = 0; i < n; ++i) {
    if (i % 10000 == 0) checkUserInterrupt();
    SEXP a = x[i];
    // Integer scalars, inner names, subclasses and other metadata retain
    // element-wise dispatch.
    if (TYPEOF(a) != REALSXP || Rf_xlength(a) != 1 || attribute_count(a) != 2)
      return R_NilValue;
    SEXP cls = Rf_getAttrib(a, R_ClassSymbol);
    SEXP u = Rf_getAttrib(a, units_symbol);
    if (cls != valid_class) {
      if (Rf_isNull(u) || !exact_class(a, "units")) return R_NilValue;
      valid_class = cls;
    }
    auto object = by_object.find(u);
    if (object != by_object.end()) {
      id[i] = object->second;
    } else {
      std::string key = unit_key(u);
      if (key.empty()) return R_NilValue;
      auto found = by_key.find(key);
      int group;
      if (found == by_key.end()) {
        units.push_back(u);
        group = units.size();
        by_key.emplace(key, group);
      } else group = found->second;
      by_object.emplace(u, group);
      id[i] = group;
    }
    values[i] = REAL(a)[0];
  }
  return List::create(_["values"] = values, _["id"] = id,
                      _["units"] = wrap(units));
}

// Reproduce lapply(values, .as.units, value = unit) for plain double values.
// Unit arithmetic and metadata selection happen in R before this call.
// [[Rcpp::export(rng=false)]]
List mixed_reconstruct(NumericVector values, RObject unit) {
  R_xlen_t n = values.size();
  List out(n);
  CharacterVector cls = CharacterVector::create("units");
  SEXP units_symbol = Symbol("units");
  // Plain SEXP construction per element; see mixed_prepare().
  for (R_xlen_t i = 0; i < n; ++i) {
    if (i % 10000 == 0) checkUserInterrupt();
    Shield<SEXP> scalar(Rf_ScalarReal(values[i]));
    Rf_setAttrib(scalar, units_symbol, unit);
    Rf_setAttrib(scalar, R_ClassSymbol, cls);
    out[i] = scalar;
  }
  if (values.hasAttribute("names")) out.names() = values.names();
  return out;
}
