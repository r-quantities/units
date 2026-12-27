#include "session.h"

#include <unordered_map>

using namespace Rcpp;
using udu::Unit;

namespace units {

namespace {

std::string legacy_text(const List& unit) {
  std::vector<std::string> parts[2];
  const char* fields[] = {"numerator", "denominator"};
  for (int i = 0; i < 2; ++i) {
    if (!unit.containsElementNamed(fields[i]))
      raise("not a unit");
    parts[i] = text_of(as<CharacterVector>(unit[fields[i]]));
  }
  // A lone logarithm or offset is not a factor.
  if (parts[0].size() == 1 && parts[1].empty())
    return parts[0][0];
  std::string out = "1";
  for (int i = 0; i < 2; ++i)
    for (const std::string& s : parts[i])
      out += (i ? "/(" : "*(") + s + ")";
  return out;
}

/// For programs, errors have less detail in R than in the library.
std::string type_of(udu::Errc code, bool reading) {
  switch (code) {
    case udu::Errc::unknown_identifier:
      return "unknown_unit";
    case udu::Errc::syntax:
    case udu::Errc::invalid_utf8:
    case udu::Errc::invalid_date:
      return "parse";
    case udu::Errc::not_convertible:
    case udu::Errc::reciprocal_only:
      return "not_convertible";
    case udu::Errc::offset_in_operation:
    case udu::Errc::level_in_operation:
    case udu::Errc::wrong_base:
      return reading ? "parse" : "not_meaningful";
    case udu::Errc::already_defined:
    case udu::Errc::circular_definition:
    case udu::Errc::invalid_database:
    case udu::Errc::not_installed:
      return "definition";
    default:
      return reading ? "parse" : "";
  }
}

CharacterVector classes(const std::string& name, const std::string& type) {
  if (type.empty())
    return CharacterVector::create(name);
  return CharacterVector::create(name + "_" + type, name);
}

}  // namespace

udu::System& system() {
  // Never destroyed: R may exit at any point.
  static udu::System* s = new udu::System(udu::System::empty());
  return *s;
}

udu::ParseOptions& options() {
  static udu::ParseOptions o;
  return o;
}

// ---- Errors ----

void raise(const std::string& message, const std::string& type) {
  // Rcpp::stop() cannot set the class
  const Function condition("errorCondition", R_BaseNamespace);
  const Function signal("stop", R_BaseNamespace);
  signal(condition(strings({message}),
                   _["class"] = classes("units_error", type)));
  stop("%s", message);  // never reached
}

void warn(const std::string& message) {
  const Function condition("warningCondition", R_BaseNamespace);
  const Function signal("warning", R_BaseNamespace);
  signal(condition(strings({message}),
                   _["class"] = classes("units_warning", "")));
}

void fail(const udu::Error& e, const std::string& text,
          const std::string& type) {
  std::string message = e.message;
  if (!text.empty() && e.code != udu::Errc::unknown_identifier)
    message = "cannot read '" + text + "' as a unit: " + message;
  // Instead of the option of C++ to allow it
  if (e.code == udu::Errc::reciprocal_only)
    message = message.substr(0, message.rfind(". ")) + ". Convert 1/x instead.";
  if (!e.suggestion.empty())
    message += " Did you mean '" + e.suggestion + "'?";
  if (e.code == udu::Errc::unknown_identifier)
    message +=
        "\nSee valid_units() for the units available, and "
        "install_unit() to define new ones.";
  if (e.code == udu::Errc::level_in_operation && text.empty())
    message +=
        "\nTo scale a level, add a gain in decibels, or convert it "
        "first to the quantity that it measures.";
  raise(message, type.empty() ? type_of(e.code, !text.empty()) : type);
}

// ---- Objects ----

std::string text_of(String s) {
  s.set_encoding(CE_UTF8);
  return s.get_cstring();
}

std::vector<std::string> text_of(const CharacterVector& x) {
  std::vector<std::string> out;
  for (const auto& s : x)
    out.push_back(text_of(String(s)));
  return out;
}

CharacterVector strings(const std::vector<std::string>& x) {
  CharacterVector out(x.size());
  for (std::size_t i = 0; i < x.size(); ++i)
    out[i] = String(x[i]);  // wrap() would not mark them as UTF-8
  return out;
}

Unit read(const String& s) {
  if (s.get_sexp() == NA_STRING)
    raise("a missing value for units is not allowed");
  const std::string text = text_of(s);
  return value(system().try_parse(text, options()), text);
}

Unit find(const String& s) {
  if (s.get_sexp() == NA_STRING)
    return Unit();
  auto u = system().try_parse(text_of(s), options());
  return u ? *u : Unit();
}

CharacterVector key(Unit u) {
  // By the address of the text, which is unique in R and which each object
  // keeps alive.
  static auto& keys = *new std::unordered_map<SEXP, CharacterVector>;
  String text(u.str());
  text.set_encoding(CE_UTF8);  // creates the string of R
  auto i = keys.find(text.get_sexp());
  if (i != keys.end())
    return i->second;
  CharacterVector out = CharacterVector::create(text);
  out.attr("class") = "symbolic_units";
  keys.emplace(text.get_sexp(), out);
  return out;
}

bool is_string(const RObject& x) {
  if (!is<CharacterVector>(x))
    return false;
  const CharacterVector s(x);
  return s.size() == 1 && !CharacterVector::is_na(s[0]);
}

Unit unit_of(const RObject& x) {
  if (is_string(x))
    return read(as<CharacterVector>(x)[0]);
  if (!is<List>(x))
    raise("not a unit");
  const std::string text = legacy_text(as<List>(x));
  return value(system().try_parse(text), text);
}

bool has_units(const RObject& x) {
  return x.inherits("units");
}

Unit units_of(const RObject& x) {
  if (has_units(x))
    return unit_of(x.attr("units"));
  return system().parse("");
}

Unit scaled_point(Unit a, Unit b) {
  auto is_point = [](Unit u) {
    return u && u.kind() != udu::Kind::linear;
  };
  auto is_number = [&](Unit u) {
    return u && !is_point(u) &&
           relation(u, system().parse("")) == udu::Relation::same_dimension;
  };
  if (is_point(a) && is_number(b))
    return a;
  if (is_point(b) && is_number(a))
    return b;
  return Unit();
}

udu::Operation operation(const std::string& op) {
  return op == "+"   ? udu::Operation::add
         : op == "-" ? udu::Operation::subtract
                     : udu::Operation::compare;
}

NumericVector same_shape(const RObject& x, R_xlen_t n) {
  NumericVector out = no_init(n);
  // Rcpp has no function for this. clone() would write the values twice.
  SHALLOW_DUPLICATE_ATTRIB(out, x);
  return out;
}

RObject convert(const RObject& x, const udu::Converter& c) {
  if (c.is_identity())
    return x;
  const NumericVector in(x);
  NumericVector out = same_shape(x, in.size());
  c(span(in), span(out));
  return out;
}

}  // namespace units
