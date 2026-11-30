// Experimental prototypes only: compiled into a temporary sourceCpp cache.
#include <Rcpp.h>
#include <unordered_map>
#include <string>
using namespace Rcpp;
// [[Rcpp::plugins(cpp11)]]

static void append_terms(std::string &key, SEXP terms) {
  if (TYPEOF(terms) != STRSXP || ATTRIB(terms) != R_NilValue)
    stop("prototype expects unadorned character unit terms");
  key += std::to_string(XLENGTH(terms)) + ":";
  for (R_xlen_t j = 0; j < XLENGTH(terms); ++j) {
    SEXP token = STRING_ELT(terms, j);
    if (token == NA_STRING) { key += "N;"; continue; }
    std::string value(Rf_translateCharUTF8(token));
    key += "S" + std::to_string(value.size()) + ":" + value;
  }
}

// IDs identify exact numerator/denominator sequences, not convertible units.
// Pointer reuse is only a shortcut; structurally equal distinct objects merge.
// [[Rcpp::export]]
IntegerVector discover_native(List x, bool cache_pointers = true) {
  IntegerVector ids(x.size());
  std::unordered_map<SEXP, int> pointers;
  std::unordered_map<std::string, int> dictionary;
  SEXP unit_symbol = Rf_install("units");
  int next = 0;
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    SEXP element = x[i];
    SEXP u = Rf_getAttrib(element, unit_symbol);
    if (cache_pointers) {
      auto found = pointers.find(u);
      if (found != pointers.end()) { ids[i] = found->second; continue; }
    }
    std::string key;
    if (u == R_NilValue) key = "NULL";
    else {
      if (TYPEOF(u) != VECSXP || XLENGTH(u) != 2 || !Rf_inherits(u, "symbolic_units"))
        stop("prototype expects standard symbolic_units");
      SEXP cls = Rf_getAttrib(u, R_ClassSymbol);
      if (TYPEOF(cls) != STRSXP || XLENGTH(cls) != 1)
        stop("prototype does not support symbolic_units subclasses");
      for (SEXP a = ATTRIB(u); a != R_NilValue; a = CDR(a))
        if (TAG(a) != R_NamesSymbol && TAG(a) != R_ClassSymbol)
          stop("prototype does not support additional unit attributes");
      SEXP names = Rf_getAttrib(u, R_NamesSymbol);
      if (TYPEOF(names) != STRSXP || XLENGTH(names) != 2 ||
          std::string(CHAR(STRING_ELT(names, 0))) != "numerator" ||
          std::string(CHAR(STRING_ELT(names, 1))) != "denominator")
        stop("prototype expects numerator/denominator fields in standard order");
      key = "U";
      append_terms(key, VECTOR_ELT(u, 0));
      key += "/";
      append_terms(key, VECTOR_ELT(u, 1));
    }
    auto found = dictionary.find(key);
    int id;
    if (found == dictionary.end()) { id = ++next; dictionary.emplace(key, id); }
    else id = found->second;
    ids[i] = id;
    if (cache_pointers) pointers.emplace(u, id);
  }
  return ids;
}

// Deliberately unsafe control: demonstrates why addresses alone are insufficient.
// [[Rcpp::export]]
IntegerVector discover_pointer_only(List x) {
  IntegerVector ids(x.size());
  std::unordered_map<SEXP, int> pointers;
  SEXP unit_symbol = Rf_install("units");
  int next = 0;
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    SEXP u = Rf_getAttrib(x[i], unit_symbol);
    auto found = pointers.find(u);
    if (found == pointers.end()) { pointers.emplace(u, ++next); ids[i] = next; }
    else ids[i] = found->second;
  }
  return ids;
}
