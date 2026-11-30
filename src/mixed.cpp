#include <Rcpp.h>
#include <Rversion.h>
#include <unordered_map>
#include <string>
#include <vector>
#include <climits>

using namespace Rcpp;

namespace {

bool only_attributes(SEXP x, SEXP first, SEXP second) {
#if R_VERSION >= R_Version(4, 6, 0)
  // R 4.6 no longer exposes the attribute pairlist through ATTRIB().
  R_xlen_t allowed = R_hasAttrib(x, first);
  if (second != first) allowed += R_hasAttrib(x, second);
  return R_getAttribCount(x) == allowed;
#else
  for (SEXP a = ATTRIB(x); a != R_NilValue; a = CDR(a))
    if (TAG(a) != first && TAG(a) != second) return false;
  return true;
#endif
}

bool no_attributes(SEXP x) {
#if R_VERSION >= R_Version(4, 6, 0)
  return R_getAttribCount(x) == 0;
#else
  return ATTRIB(x) == R_NilValue;
#endif
}

bool exact_class(SEXP x, const char *name) {
  SEXP cls = Rf_getAttrib(x, R_ClassSymbol);
  return !Rf_isS4(x) && TYPEOF(cls) == STRSXP && XLENGTH(cls) == 1 &&
    no_attributes(cls) && STRING_ELT(cls, 0) != NA_STRING &&
    Rf_getCharCE(STRING_ELT(cls, 0)) != CE_BYTES &&
    std::string(CHAR(STRING_ELT(cls, 0))) == name;
}

bool append_terms(std::string &key, SEXP terms) {
  if (TYPEOF(terms) != STRSXP || !no_attributes(terms)) return false;
  key += std::to_string(XLENGTH(terms)) + ":";
  for (R_xlen_t j = 0; j < XLENGTH(terms); ++j) {
    SEXP token = STRING_ELT(terms, j);
    if (token == NA_STRING || Rf_getCharCE(token) == CE_BYTES) return false;
    std::string text(Rf_translateCharUTF8(token));
    key += std::to_string(text.size()) + ":" + text;
  }
  return true;
}

} // namespace

// A per-call structural dictionary only. No pointer cache or object mutation.
// NULL means that arithmetic must use the existing element-wise method.
// [[Rcpp::export(rng=false)]]
SEXP mixed_prepare(List x) {
  R_xlen_t n = x.size();
  if (n > INT_MAX) return R_NilValue;
  NumericVector values(n);
  IntegerVector id(n);
  std::vector<int> first;
  std::vector<SEXP> units;
  std::unordered_map<std::string, int> dictionary;
  SEXP unit_symbol = Rf_install("units");
  for (R_xlen_t i = 0; i < n; ++i) {
    if (i % 10000 == 0) checkUserInterrupt();
    SEXP a = x[i];
    // Restrict the fast path to plain double scalars. Integer scalars, inner
    // names, errors, subclasses and other metadata retain element-wise dispatch.
    if (TYPEOF(a) != REALSXP || XLENGTH(a) != 1 || !exact_class(a, "units") ||
        !only_attributes(a, unit_symbol, R_ClassSymbol)) return R_NilValue;
    SEXP u = Rf_getAttrib(a, unit_symbol);
    if (TYPEOF(u) != VECSXP || XLENGTH(u) != 2 ||
        !exact_class(u, "symbolic_units") ||
        !only_attributes(u, R_NamesSymbol, R_ClassSymbol)) return R_NilValue;
    SEXP names = Rf_getAttrib(u, R_NamesSymbol);
    if (TYPEOF(names) != STRSXP || XLENGTH(names) != 2 || !no_attributes(names) ||
        STRING_ELT(names, 0) == NA_STRING || STRING_ELT(names, 1) == NA_STRING ||
        Rf_getCharCE(STRING_ELT(names, 0)) == CE_BYTES ||
        Rf_getCharCE(STRING_ELT(names, 1)) == CE_BYTES ||
        std::string(CHAR(STRING_ELT(names, 0))) != "numerator" ||
        std::string(CHAR(STRING_ELT(names, 1))) != "denominator") return R_NilValue;
    std::string key;
    if (!append_terms(key, VECTOR_ELT(u, 0))) return R_NilValue;
    key += "/";
    if (!append_terms(key, VECTOR_ELT(u, 1))) return R_NilValue;
    auto found = dictionary.find(key);
    if (found == dictionary.end()) {
      int group = first.size() + 1;
      dictionary.emplace(key, group);
      first.push_back(i + 1);
      units.push_back(u);
      id[i] = group;
    } else id[i] = found->second;
    values[i] = REAL_ELT(a, 0);
  }
  List unit_dictionary(units.size());
  for (size_t i = 0; i < units.size(); ++i) unit_dictionary[i] = units[i];
  return List::create(_["values"] = values, _["id"] = id,
                      _["first"] = first, _["units"] = unit_dictionary);
}

// Reproduce lapply(values, .as.units, value = unit) for plain atomic values.
// Unit arithmetic and metadata selection happen in R before this call.
// [[Rcpp::export(rng=false)]]
List mixed_reconstruct(SEXP values, SEXP unit) {
  int type = TYPEOF(values);
  if (Rf_isS4(values) ||
      (type != REALSXP && type != INTSXP && type != LGLSXP && type != CPLXSXP))
    stop("expected plain numeric or logical values");
  if (!only_attributes(values, R_NamesSymbol, R_NamesSymbol))
    stop("unsupported value attributes");
  R_xlen_t n = XLENGTH(values);
  List out(n);
  Shield<SEXP> cls(Rf_mkString("units"));
  SEXP unit_symbol = Rf_install("units");
  for (R_xlen_t i = 0; i < n; ++i) {
    if (i % 10000 == 0) checkUserInterrupt();
    SEXP scalar = PROTECT(Rf_allocVector(type, 1));
    switch (type) {
    case REALSXP: REAL(scalar)[0] = REAL_ELT(values, i); break;
    case INTSXP: INTEGER(scalar)[0] = INTEGER_ELT(values, i); break;
    case LGLSXP: LOGICAL(scalar)[0] = LOGICAL_ELT(values, i); break;
    case CPLXSXP: COMPLEX(scalar)[0] = COMPLEX(values)[i]; break;
    }
    Rf_setAttrib(scalar, unit_symbol, unit);
    Rf_setAttrib(scalar, R_ClassSymbol, cls);
    out[i] = scalar;
    UNPROTECT(1);
  }
  SEXP names = Rf_getAttrib(values, R_NamesSymbol);
  if (names != R_NilValue) Rf_setAttrib(out, R_NamesSymbol, names);
  return out;
}
