// The unit system in use, and the relation between R objects and units.
#ifndef units_session__h
#define units_session__h

#include <Rcpp.h>
#include <udu/udu.hpp>

#include <span>
#include <string>
#include <vector>

namespace units {

/// The system in use. Objects only hold text, which means what its present
/// definitions say, so it can be replaced at any time.
udu::System& system();

/// How texts are read. Those of the objects mean the same in any case.
udu::ParseOptions& options();

/// Raises an R error with class "units_error". `type` is the last part of a
/// more specific class, if any: see ?`units-conditions`.
[[noreturn]] void raise(const std::string& message,
                        const std::string& type = "");
/// The same for a warning, with class "units_warning".
void warn(const std::string& message);
/// Raises an R error from one of the library. `text` is the one that was being
/// read, if any. The type is given by the error by default.
[[noreturn]] void fail(const udu::Error&, const std::string& text = "",
                       const std::string& type = "");

/// Text in UTF-8, from R and to R.
std::string text_of(Rcpp::String);
std::vector<std::string> text_of(const Rcpp::CharacterVector&);
Rcpp::CharacterVector strings(const std::vector<std::string>&);

/// Unit of a string. An error if it is missing or cannot be read.
udu::Unit read(const Rcpp::String&);
/// Null instead of an error: a unit that has been removed, or that was defined
/// in the session where the object was saved.
udu::Unit find(const Rcpp::String&);
/// The object that represents a unit in R: its canonical text, with class
/// "symbolic_units". All the objects with the same unit share it.
Rcpp::CharacterVector key(udu::Unit);

/// From an R attribute: a string, or a list with the numerator and the
/// denominator, as in versions of the package before 2.0.
udu::Unit unit_of(const Rcpp::RObject& attribute);
/// Units of an object; 1 if it has none.
udu::Unit units_of(const Rcpp::RObject&);
bool has_units(const Rcpp::RObject&);
/// Not a missing value nor more than a string.
bool is_string(const Rcpp::RObject&);

/// A vector with the attributes of `x`, of the same size `n`, and no values.
Rcpp::NumericVector same_shape(const Rcpp::RObject& x, R_xlen_t n);
/// A copy of `x` with its attributes, or `x` itself if nothing changes.
Rcpp::RObject convert(const Rcpp::RObject& x, const udu::Converter&);

/// View of a vector of R.
template <class V>
auto span(V& x) {
  return std::span(x.begin(), static_cast<std::size_t>(x.size()));
}

/// For a product or a quotient: the unit with its own zero, if one of them has
/// it and the other one is only a number, such as 1 or %. The result is a
/// difference, but it is easily read as a value with the zero: 20 * degC.
/// Null otherwise.
udu::Unit scaled_point(udu::Unit, udu::Unit);

/// Of `+`, `-` or a comparison.
udu::Operation operation(const std::string& op);

template <class T>
T value(udu::Result<T> r, const std::string& text = "",
        const std::string& type = "") {
  if (!r)
    fail(r.error(), text, type);
  return std::move(r).value();
}

}  // namespace units

#endif
