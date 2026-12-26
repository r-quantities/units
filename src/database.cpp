// Loading databases, and units defined by the user.
#include "session.h"

using namespace Rcpp;
using udu::Definition;
using units::text_of;
using units::value;

namespace {

String joined(const std::vector<std::string>& v, std::size_t from) {
  std::string s;
  for (std::size_t i = from; i < v.size(); ++i)
    s += (i > from ? ", " : "") + v[i];
  return String(s);
}

String first(const std::vector<std::string>& v) {
  return String(v.empty() ? "" : v[0]);
}

}  // namespace

/// The built-in database if there is no path.
// [[Rcpp::export(rng=false)]]
void ud_load(std::string path, bool add) {
  if (add) {
    value(units::system().try_load_file(path), "", "definition");
  } else if (path.empty()) {
    units::system() = udu::System();
  } else {
    udu::System next = udu::System::empty();
    value(next.try_load_file(path), "", "definition");
    units::system() = std::move(next);
  }
}

/// Version of udu++.
// [[Rcpp::export(rng=false)]]
std::string ud_version() {
  return udu::version();
}

/// Whether numbers after a division are read like any other factor.
// [[Rcpp::export(rng=false)]]
void ud_strict(bool strict) {
  units::options().strict = strict;
}

/// Returns the identifiers that had another meaning.
// [[Rcpp::export(rng=false)]]
CharacterVector ud_install(CharacterVector symbol, CharacterVector name,
                           CharacterVector def, bool dimensionless,
                           bool override) {
  Definition d;
  d.symbols = text_of(symbol);
  for (const std::string& s : text_of(name))
    d.names.emplace_back(s, "");  // without plural
  if (def.size())
    d.def = text_of(def)[0];
  d.dimensionless = dimensionless;
  d.override_existing = override;
  d.strict = units::options().strict;
  std::vector<std::string> redefined;
  for (const auto& r : value(units::system().try_install(std::move(d)), "",
                             "definition"))
    redefined.push_back("'" + r.identifier + "' (was " + describe(r.before) +
                        ")");
  return units::strings(redefined);
}

/// Returns the identifiers that the user did not define.
// [[Rcpp::export(rng=false)]]
CharacterVector ud_remove(CharacterVector id) {
  auto& system = units::system();
  std::vector<std::string> installed, foreign;
  for (const std::string& s : text_of(id)) {
    if (system.installed(s))
      installed.push_back(s);
    else if (system.lookup(s).entry)
      foreign.push_back(s);
  }
  value(system.try_remove(installed), "", "definition");
  return units::strings(foreign);
}

// [[Rcpp::export(rng=false)]]
List ud_entries() {
  const std::vector<udu::Entry> all = units::system().entries();
  const R_xlen_t n = static_cast<R_xlen_t>(all.size());
  CharacterVector symbol(n), symbols(n), singular(n), singulars(n), plural(n),
      plurals(n), def(n), description(n), category(n), file(n);
  LogicalVector dimensionless(n);
  for (R_xlen_t i = 0; i < n; ++i) {
    const Definition& d = all[i].definition;
    std::vector<std::string> one, many;
    for (const udu::Name& name : d.names) {
      one.push_back(name.singular);
      if (name.plural && !name.plural->empty())
        many.push_back(*name.plural);
    }
    symbol[i] = first(d.symbols);
    symbols[i] = joined(d.symbols, 1);
    singular[i] = first(one);
    singulars[i] = joined(one, 1);
    plural[i] = first(many);
    plurals[i] = joined(many, 1);
    def[i] = String(d.constant.empty() ? d.def : d.constant);
    description[i] = String(d.description);
    category[i] = String(d.category);
    file[i] = String(all[i].origin);
    dimensionless[i] = d.dimensionless;
  }
  return List::create(
      _["symbol"] = symbol, _["symbol_aliases"] = symbols,
      _["name_singular"] = singular, _["name_singular_aliases"] = singulars,
      _["name_plural"] = plural, _["name_plural_aliases"] = plurals,
      _["def"] = def, _["definition"] = description,
      _["dimensionless"] = dimensionless, _["category"] = category,
      _["file"] = file);
}

// [[Rcpp::export(rng=false)]]
List ud_prefixes() {
  const std::vector<udu::Prefix> all = units::system().prefixes();
  const R_xlen_t n = static_cast<R_xlen_t>(all.size());
  CharacterVector symbol(n), symbols(n), name(n);
  NumericVector number(n);
  for (R_xlen_t i = 0; i < n; ++i) {
    symbol[i] = first(all[i].symbols);
    symbols[i] = joined(all[i].symbols, 1);
    name[i] = first(all[i].names);
    number[i] = std::stod(all[i].value);
  }
  return List::create(_["symbol"] = symbol, _["symbol_aliases"] = symbols,
                      _["name"] = name, _["value"] = number);
}
