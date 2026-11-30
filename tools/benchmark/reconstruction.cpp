// Benchmark-only prototype; no arithmetic or unit conversion is performed here.
#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export(rng=false)]]
List reconstruct_native(SEXP values, SEXP unit) {
  int type = TYPEOF(values);
  if (Rf_isS4(values) ||
      (type != REALSXP && type != INTSXP && type != LGLSXP && type != CPLXSXP))
    stop("expected plain numeric or logical values");
  for (SEXP a = ATTRIB(values); a != R_NilValue; a = CDR(a))
    if (TAG(a) != R_NamesSymbol) stop("unsupported value attributes");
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
