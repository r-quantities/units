/// @file
/// The public interface of udu++: units of measurement at run time.
#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <span>
#include <stdexcept>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

/// @defgroup api_version Version
/// Which udu++ this is.
/// @{

// CMakeLists.txt reads these lines: the version is written only here.
#define UDUPP_VERSION_MAJOR 0  ///< 1 in 1.2.3
#define UDUPP_VERSION_MINOR 1  ///< 2 in 1.2.3
#define UDUPP_VERSION_PATCH 0  ///< 3 in 1.2.3
/// "-dev" between two releases, and empty in a release.
#define UDUPP_VERSION_SUFFIX ""

/// As a number, to compare it: 10203 for 1.2.3.
#define UDUPP_VERSION                                          \
    (UDUPP_VERSION_MAJOR * 10000 + UDUPP_VERSION_MINOR * 100 + \
     UDUPP_VERSION_PATCH)

/// @}

/// @cond
// What a shared library exports. CMakeLists.txt defines UDUPP_SHARED, also for
// the programs that use it, and UDUPP_BUILD only for the library.
#if !defined(UDUPP_SHARED)
#define UDUPP_API
#elif !defined(_WIN32)
#define UDUPP_API __attribute__((visibility("default")))
#elif defined(UDUPP_BUILD)
#define UDUPP_API __declspec(dllexport)
#else
#define UDUPP_API __declspec(dllimport)
#endif
#ifdef _MSC_VER
// Private members and base classes from the standard library
#pragma warning(push)
#pragma warning(disable : 4251 4275)
#endif
/// @endcond

/// @defgroup api_units Units
/// Units and their algebra.
/// @defgroup api_conversion Conversion
/// From one unit to another, and sums and comparisons between them.
/// @defgroup api_mixed Arrays with one unit per element
/// @defgroup api_system Systems and definitions
/// Where units come from.
/// @defgroup api_errors Errors and basic types

/// Everything in udu++.
///
/// Every operation that may fail has two versions: one whose name starts with
/// `try_`, which returns a Result, and a short one that throws Exception.
namespace udu {

namespace detail {
struct Access;
struct Node;
struct SystemImpl;
}  // namespace detail
template <class T>
class Result;

/// @ingroup api_version
/// Version of the library that is linked, such as "1.2.3" or "1.2.3-dev". It
/// is that of the header with which the library was compiled.
UDUPP_API const char* version() noexcept;

/// @addtogroup api_errors
/// @{

/// Exact exponent, always normalised, with a positive denominator.
struct UDUPP_API Rational {
    std::int32_t num = 0;  ///< with the sign
    std::int32_t den = 1;  ///< always positive

    constexpr Rational() = default;  ///< 0

    /// An integer.
    constexpr Rational(std::int32_t n) : num(n) {}

    /// Reduces the fraction. Throws std::invalid_argument if `d` is 0.
    Rational(std::int32_t n, std::int32_t d);

    /// Exact.
    friend bool operator==(const Rational&, const Rational&) = default;
};

/// The kind of an Error.
enum class Errc {
    // Reading a unit
    syntax,              ///< the text does not follow the grammar
    invalid_utf8,        ///< the text is not UTF-8
    unknown_identifier,  ///< there is no such unit
    invalid_date,        ///< the date is not complete or does not exist
    // Conversion
    not_convertible,  ///< the units measure different quantities
    reciprocal_only,  ///< see ConvertOptions::allow_reciprocal
    // Algebra
    offset_in_operation,  ///< the operation needs a unit without its own zero
    level_in_operation,   ///< a level (dBm) cannot be in a product or a power
    overflow,             ///< out of the range of exact arithmetic
    wrong_base,           ///< of a logarithm or a power
    // Definitions
    already_defined,      ///< with another meaning, and it is not overridden
    circular_definition,  ///< a unit is defined in terms of itself
    invalid_database,     ///< the file or a definition is not valid
    not_installed,        ///< only installed units can be removed
    // Arguments
    different_systems,  ///< the units belong to two systems
    size_mismatch,      ///< the arrays have different sizes
    null_unit           ///< a unit is empty
};

/// Why an operation failed.
struct Error {
    Errc code;                 ///< for programs
    std::string message;       ///< complete sentence, ready to show
    std::size_t position = 0;  ///< first wrong byte of the text, if any
    std::size_t length = 0;    ///< number of wrong bytes, if any
    std::string suggestion;    ///< alternative spelling, if any
};

/// Thrown by the functions without `try_`.
class UDUPP_API Exception : public std::runtime_error {
public:
    /// what() is the message.
    explicit Exception(Error e)
        : std::runtime_error(e.message), error_(std::move(e)) {}

    /// The same that the `try_` version returns.
    const Error& error() const noexcept { return error_; }

private:
    Error error_;
};

/// A value or an Error. value() throws Exception if there is no value; the rest
/// never throws. As in std::optional, `*` and `->` need a value.
template <class T>
class [[nodiscard]] Result {
public:
    /// Success.
    Result(T value) : v_(std::in_place_index<0>, std::move(value)) {}

    /// Failure.
    Result(Error error) : v_(std::in_place_index<1>, std::move(error)) {}

    /// Whether there is a value.
    explicit operator bool() const noexcept { return v_.index() == 0; }

    /// Only if there is a value.
    const T& operator*() const noexcept { return *std::get_if<0>(&v_); }

    /// Only if there is a value.
    const T* operator->() const noexcept { return std::get_if<0>(&v_); }

    /// Only if there is no value.
    const Error& error() const noexcept { return *std::get_if<1>(&v_); }

    /// The value, or an Exception with the error.
    T value() && {
        return *this ? std::move(*std::get_if<0>(&v_))
                     : throw Exception(error());
    }

    /// The value, or an Exception with the error.
    const T& value() const& {
        return *this ? **this : throw Exception(error());
    }

private:
    std::variant<T, Error> v_;
};

/// @}

/// @addtogroup api_units
/// @{

/// Type of scale. All but `linear` are points, measured from a zero that
/// matters: they do not take part in products, and the subtraction of two gives
/// a `difference()`.
enum class Kind {
    linear,       ///< m, K, and also dB, the difference of two levels
    offset,       ///< degC
    logarithmic,  ///< a level: dBm, lg(re 1 mW)
    time          ///< days since 1970-01-01
};

/// How the dates after "since" are read. Both name the same instants from
/// 1582-10-15 on.
enum class Calendar {
    standard,  ///< Julian until 1582-10-04, Gregorian from 1582-10-15
    proleptic_gregorian
};

/// How System::try_parse() reads a text.
struct ParseOptions {
    Calendar calendar = Calendar::standard;  ///< for dates
    /// Products and divisions strictly from left to right. If false, a number
    /// that divides takes the next factor with it, as people read it:
    /// ml/min/1.73 m^2 is ml/min/(1.73 m^2). The texts that str() writes mean
    /// the same in both cases.
    bool strict = false;
};

/// How Unit::str(const Format&) writes a unit, for people. Not every format can
/// be read back.
struct Format {
    bool unicode = false;             ///< m² instead of m^2
    bool negative_exponents = false;  ///< m s^-1 instead of m/s
    /// Between the factors of a product, but not inside lg(re 1 mW).
    std::string_view separator = " ";
    bool caret = true;  ///< m2 and s-1 if false, but always CO2^2
    /// Around each symbol, or around the whole text if the unit has its own
    /// zero, as it is not a product.
    std::string_view quote = {};
    std::string_view one = "1";  ///< the unit 1; quoted like a symbol
};

/// Whether there is a conversion between two units.
enum class Relation {
    incompatible,    ///< they measure different quantities
    same_dimension,  ///< they are convertible
    reciprocal       ///< one is convertible to the inverse of the other: s, Hz
};

/// One factor of an expression or of a dimension: symbol and exponent.
struct Term {
    std::string_view symbol;  ///< lives as long as the system
    Rational exponent;        ///< negative if it divides
};

/// Number of an expression, as text to keep it exact: 100 m is {"100", ""} and
/// ml/(1.73 min) is {"1", "1.73"}. Without a number: {"1", ""}.
struct Coefficient {
    std::string above;  ///< before the units, "1" if there is none
    std::string below;  ///< after the bar, empty if there is none
};

/// Handle to an immutable unit. Copying is free, and it is valid as long as its
/// System. Units come from System::parse() and from operations with others.
///
/// A unit has a meaning, which `==` compares, and an expression: how it is
/// written, which same_expression() compares.
///
/// There is a `std::hash`, so units can be the keys of a `std::unordered_map`.
/// As with `==`, those with the same meaning are the same key: J and N m.
class UDUPP_API Unit {
public:
    Unit() = default;  ///< null handle

    /// Whether it is not null.
    explicit operator bool() const noexcept { return node_ != nullptr; }

    /// Whether it is an ordinary unit, or has its own zero.
    Kind kind() const noexcept;
    std::span<const Term> terms() const noexcept;  ///< as written: km, h^-1
    Coefficient coefficient() const;               ///< the number, as written
    /// The factors with a positive exponent, and the number: J for J/kg. Throws
    /// Exception (Errc::overflow) if it is out of the range of exact
    /// arithmetic, although the whole unit is not: with exponents of millions.
    Unit numerator() const;
    /// The rest, with positive exponents: kg for J/kg, and 1 if there is none.
    /// The numerator divided by it is the same expression. Throws as
    /// numerator().
    Unit denominator() const;
    /// Unit of the difference of two values: delta_degC for degC, dB for dBm,
    /// and days for a date in days. Itself if linear.
    Unit difference() const;
    /// Convertible to this one, base units only. Levels give the quantity that
    /// they measure (W), dB gives ln(re 1), and times give s since 1970-01-01.
    Unit base() const;
    /// Date of a time unit in UTC and in the standard calendar; empty for
    /// others.
    std::string origin() const;
    /// With default options, the canonical text: parsing it gives back the same
    /// expression.
    std::string str() const;
    /// For people, in the given format.
    std::string str(const Format&) const;

    /// Equivalent: N m == J, ft == 0.3048 m.
    friend UDUPP_API bool operator==(Unit, Unit) noexcept;

    /// Written alike: km/h and km h-1, but not N m and J. In that case they
    /// also mean the same.
    friend UDUPP_API bool same_expression(Unit, Unit) noexcept;

private:
    friend struct detail::Access;
    const detail::Node* node_ = nullptr;
};

/// Equivalent: N m == J, ft == 0.3048 m.
UDUPP_API bool operator==(Unit, Unit) noexcept;
/// Written alike: km/h and km h-1, but not N m and J. In that case they also
/// mean the same.
UDUPP_API bool same_expression(Unit, Unit) noexcept;

/// Whether there is a conversion between two units. Null units, and those of
/// different systems, are incompatible.
UDUPP_API Relation relation(Unit, Unit) noexcept;

/// What a unit means, as text in base units: "1000 m" for km. If it has its own
/// zero, the unit as written.
UDUPP_API std::string describe(Unit);

/// Product of units. An offset or a date takes part as its difference, and
/// levels are an error (Errc::level_in_operation).
UDUPP_API Result<Unit> try_multiply(Unit, Unit);
/// Quotient of units, with the rules of try_multiply().
UDUPP_API Result<Unit> try_divide(Unit, Unit);
/// Power of a unit. The exponent 1 is the only one valid for levels.
UDUPP_API Result<Unit> try_pow(Unit, Rational);
/// The exponent is the simplest fraction equal to the number up to rounding
/// error, with a denominator of at most 10000: 0.5, 1.0/3 and 2.53 are
/// accepted. For others, such as 0.7512345, the error is Errc::overflow. The
/// unit 1 accepts any exponent.
UDUPP_API Result<Unit> try_pow(Unit, double);

/// As try_multiply(), or throws Exception.
inline Unit operator*(Unit a, Unit b) {
    return try_multiply(a, b).value();
}

/// As try_divide(), or throws Exception.
inline Unit operator/(Unit a, Unit b) {
    return try_divide(a, b).value();
}

/// As try_pow(Unit, Rational), or throws Exception.
inline Unit pow(Unit u, Rational e) {
    return try_pow(u, e).value();
}

/// As try_pow(Unit, double), or throws Exception.
inline Unit pow(Unit u, double e) {
    return try_pow(u, e).value();
}

/// Cancels the factors with the same dimension: m/km is 1. It does not combine
/// different dimensions: J/N stays as it is. To convert the values, use
/// `converter(u, simplify(u))`.
UDUPP_API Unit simplify(Unit);

/// Written with the symbols of the present definitions instead of names: km/s
/// for kilometres per second. A date, an offset or a logarithm written as such
/// stays as it is.
UDUPP_API Unit with_symbols(Unit);

/// The opposite: written with names instead of symbols, kilometer/second for
/// km/s. Names are in singular, and a unit without one keeps its symbol: dBm.
UDUPP_API Unit with_names(Unit);

/// J for kg m^2/s^2: the first unit with a symbol in the present definitions
/// that means the same, without prefixes. The same unit if there is none.
UDUPP_API Unit named(Unit);

/// The unit of the logarithm of a quantity: lg(re mW) for mW and 10. With a
/// base other than 2, 10 and e, a multiple of ln(re mW).
UDUPP_API Result<Unit> try_log(Unit, double base);

/// The quantity of a level, for base^x: mW for lg(re mW) and 10. The base must
/// be that of the unit. To compute the values, use `converter(u, exp(u,
/// base))`.
UDUPP_API Result<Unit> try_exp(Unit, double base);

/// As try_log(), or throws Exception.
inline Unit log(Unit u, double base) {
    return try_log(u, base).value();
}

/// As try_exp(), or throws Exception.
inline Unit exp(Unit u, double base) {
    return try_exp(u, base).value();
}

/// @}

/// @addtogroup api_conversion
/// @{

/// What try_converter() accepts.
struct ConvertOptions {
    /// Also from a unit to the inverse of another: 4 s to 0.25 Hz.
    bool allow_reciprocal = false;
};

/// Conversion between two units, as a small value: affine, reciprocal, or an
/// affine step, then an exponential or a logarithm, then another affine step.
class UDUPP_API Converter {
public:
    bool is_identity() const noexcept;  ///< whether values do not change
    double operator()(double x) const noexcept;  ///< converts one value
    /// Formula applied to `x`, for example "1.8*x + 32".
    std::string expression(std::string_view x = "x") const;
    /// Input and output may be the same array, and must have the same size.
    /// Otherwise, it throws Exception.
    void operator()(std::span<const double> in, std::span<double> out) const;
    /// The same for `float`. The factors are still `double`.
    void operator()(std::span<const float> in, std::span<float> out) const;

private:
    friend struct detail::Access;
    enum class Op : std::uint8_t {
        identity,
        multiply,
        divide,
        affine,
        reciprocal,
        exponential,
        logarithm
    };
    enum class Base : std::uint8_t {
        two,
        ten,
        e
    };

    struct Affine {
        double p = 1, q = 1, r = 0;  // (x*p + r)/q

        double operator()(double x) const noexcept { return (x * p + r) / q; }
    };

    template <class T>
    void run(const T* in, T* out, std::size_t n) const noexcept;
    Op op_ = Op::identity;
    Base base_ = Base::e;
    Affine first_;  // x*p, x/q, (x*p + r)/q, p/x
    Affine last_;   // after the exponential or the logarithm
};

/// How to convert values in `from` to values in `to`. The error is
/// Errc::not_convertible or Errc::reciprocal_only.
UDUPP_API Result<Converter> try_converter(Unit from, Unit to,
                                          ConvertOptions = {});

/// As try_converter(), or throws Exception.
inline Converter converter(Unit from, Unit to, ConvertOptions o = {}) {
    return try_converter(from, to, o).value();
}

/// The operations of try_combine().
enum class Operation {
    add,       ///< x + y
    subtract,  ///< x - y
    compare    ///< x < y, x == y...
};

/// How to compute `x op y`: apply each converter to its operand, then operate
/// on the numbers.
struct Combined {
    Unit unit;        ///< of the result; null for comparisons
    Converter left;   ///< for x
    Converter right;  ///< for y
};

/// Applies the rules for points and differences: degC - degC gives delta_degC,
/// degC + K gives degC, degC + degC is an error. The same goes for levels (dBm
/// and dB) and times. Never uses reciprocals.
UDUPP_API Result<Combined> try_combine(Unit left, Unit right, Operation);

/// As try_combine(), or throws Exception.
inline Combined combine(Unit left, Unit right, Operation o) {
    return try_combine(left, right, o).value();
}

/// @}

/// @addtogroup api_mixed
///
/// All the arrays of a call have the same size, except where noted. An output
/// may be the same array as an input. Units that no element uses are ignored,
/// and unit algebra runs once per distinct unit or pair. If there is an error,
/// the contents of the outputs are not specified.
/// @{

/// Marks a missing unit in the ids that the functions below write.
constexpr std::int32_t missing_id = INT32_MIN;

/// One unit per element: units[ids[i] - first_id]. An id outside the range, or
/// that of a null unit, marks a missing unit; its result is NaN.
struct Mixed {
    std::span<const double> values;     ///< one for each element
    std::span<const std::int32_t> ids;  ///< one for each element
    std::span<const Unit> units;        ///< of any size
    std::int32_t first_id = 0;          ///< the id of the first unit: 0, 1...
};

/// Everything to a single unit.
UDUPP_API Result<std::monostate> try_convert(const Mixed&, Unit target,
                                             std::span<double> out,
                                             ConvertOptions = {});

/// Each element to the unit of the same element of `target`, whose values are
/// not used.
UDUPP_API Result<std::monostate> try_convert(const Mixed&, const Mixed& target,
                                             std::span<double> out,
                                             ConvertOptions = {});

/// Changes the ids so that they refer to the units returned: the distinct ones
/// that are used, in order of appearance. Units are distinct if they are not
/// written alike. Missing units get `missing_id`.
UDUPP_API std::vector<Unit> normalize(std::span<std::int32_t> ids,
                                      std::span<const Unit> units,
                                      std::int32_t first_id = 0);

/// Products element by element. Returns the distinct units of the result, in
/// order of appearance, which `out_ids` refers to with the `first_id` of the
/// left operand.
UDUPP_API Result<std::vector<Unit>> try_multiply(
    const Mixed&, const Mixed&, std::span<double> out,
    std::span<std::int32_t> out_ids);
/// Quotients element by element, as try_multiply(const Mixed&, const Mixed&,
/// std::span<double>, std::span<std::int32_t>).
UDUPP_API Result<std::vector<Unit>> try_divide(const Mixed&, const Mixed&,
                                               std::span<double> out,
                                               std::span<std::int32_t> out_ids);

/// Both operands converted, so that the operation is then plain arithmetic. The
/// units are returned as in the products; comparisons have none, and `out_ids`
/// can be empty.
UDUPP_API Result<std::vector<Unit>> try_combine(
    const Mixed& left, const Mixed& right, Operation,
    std::span<double> out_left, std::span<double> out_right,
    std::span<std::int32_t> out_ids);

/// As try_convert(), or throws Exception.
inline void convert(const Mixed& m, Unit target, std::span<double> out,
                    ConvertOptions o = {}) {
    try_convert(m, target, out, o).value();
}

/// As try_convert(), or throws Exception.
inline void convert(const Mixed& m, const Mixed& target, std::span<double> out,
                    ConvertOptions o = {}) {
    try_convert(m, target, out, o).value();
}

/// As try_multiply(), or throws Exception.
inline std::vector<Unit> multiply(const Mixed& a, const Mixed& b,
                                  std::span<double> out,
                                  std::span<std::int32_t> out_ids) {
    return try_multiply(a, b, out, out_ids).value();
}

/// As try_divide(), or throws Exception.
inline std::vector<Unit> divide(const Mixed& a, const Mixed& b,
                                std::span<double> out,
                                std::span<std::int32_t> out_ids) {
    return try_divide(a, b, out, out_ids).value();
}

/// As try_combine(), or throws Exception.
inline std::vector<Unit> combine(const Mixed& left, const Mixed& right,
                                 Operation o, std::span<double> out_left,
                                 std::span<double> out_right,
                                 std::span<std::int32_t> out_ids) {
    return try_combine(left, right, o, out_left, out_right, out_ids).value();
}

/// @}

/// @addtogroup api_system
/// @{

/// A name of a unit, such as foot and feet.
struct Name {
    /// {"foot", "feet"}
    Name(std::string one, std::optional<std::string> many = std::nullopt)
        : singular(std::move(one)), plural(std::move(many)) {}

    /// With a regular plural.
    Name(const char* one) : singular(one) {}

    std::string singular;               ///< foot
    std::optional<std::string> plural;  ///< regular if null, none if empty

    /// The same texts.
    friend bool operator==(const Name&, const Name&) = default;
};

/// Definition of a unit. It needs a name or a symbol, and one of `def`, `base`
/// and `constant` at most. The first name and symbol are the preferred ones.
struct Definition {
    // With {}, compilers do not warn about those missing in {.names = ...}
    std::vector<Name> names{};           ///< without case, and with a plural
    std::vector<std::string> symbols{};  ///< with case, and without a plural
    std::string def{};  ///< expression, such as "1000 m"; empty for a base unit
    std::string base{};      ///< dimension name; empty for a derived unit
    std::string constant{};  ///< "pi": the exact constant, without definition
    bool dimensionless = false;  ///< a base unit that converts to 1: radian
    /// Changes the meaning of identifiers that exist, instead of an error.
    bool override_existing = false;
    bool strict = false;        ///< how `def` is read: see ParseOptions
    std::string category{};     ///< such as "accepted" for use with the SI
    std::string description{};  ///< free text
};

/// A prefix, such as kilo.
struct Prefix {
    std::vector<std::string> names{};    ///< without case
    std::vector<std::string> symbols{};  ///< with case
    std::string value{};  ///< a positive number, as text so that it stays exact
};

/// A definition of a System, and where it comes from.
struct Entry {
    Definition definition;  ///< with the identifiers in use
    std::string origin;     ///< "built-in", a file name or "user"
};

/// How an identifier is read, without creating anything.
struct Lookup {
    /// Null if unknown. It lives as long as the system.
    const Entry* entry = nullptr;
    std::string_view prefix;  ///< empty for an exact match
    /// Another possible reading, or null: Pa hides peta + a.
    const Entry* hidden = nullptr;
};

/// An identifier with a new meaning, and the unit that it was before.
struct Redefined {
    std::string identifier;  ///< a name or a symbol
    Unit before;             ///< what it was
};

/// A set of units and prefixes, and everything made with them.
///
/// It must outlive its units. Everything can be called from several threads at
/// once, except for moving and destroying it. A copy is not possible; a move
/// keeps the units valid.
///
/// Its memory is only freed when it is destroyed, so it grows with each new
/// text or unit, and with each change of the definitions.
///
/// The functions that change definitions are all or nothing. What can be read
/// already, prefixed units included, keeps its meaning: to define it again with
/// the same meaning has no effect, and with another one is an error
/// (Errc::already_defined), unless the definition says that it overrides it.
/// Then, units defined in terms of it follow the change. The `Unit` objects
/// that exist never change.
class UDUPP_API System {
public:
    System();                   ///< with the built-in database
    static System empty();      ///< without units or prefixes
    System(System&&) noexcept;  ///< the units stay valid
    /// The units of the system that is replaced are not valid any more.
    System& operator=(System&&) noexcept;
    ~System();

    /// Reads the text of a unit. The result is remembered, so reading the same
    /// text again is fast. New texts with many numbers of 19 digits are the
    /// slowest, with tens of milliseconds per kB: limit the length of those
    /// that come from outside.
    Result<Unit> try_parse(std::string_view, ParseOptions = {}) const;

    /// As try_parse(), or throws Exception.
    Unit parse(std::string_view s, ParseOptions options = {}) const {
        return try_parse(s, options).value();
    }

    /// What an identifier is, with or without prefix.
    Lookup lookup(std::string_view identifier) const;
    std::vector<Entry> entries() const;    ///< all the definitions in use
    std::vector<Prefix> prefixes() const;  ///< all the prefixes

    /// Adds the units and prefixes of a database, in the YAML subset or in the
    /// XML of udunits2. `origin` identifies it in errors and in entries().
    Result<std::monostate> try_load(std::string_view text, std::string origin);
    /// The same for a file, whose origin is its path. The XML files that it
    /// imports are loaded too.
    Result<std::monostate> try_load_file(const std::string& path);

    /// As try_load(), or throws Exception.
    void load(std::string_view text, std::string origin) {
        try_load(text, std::move(origin)).value();
    }

    /// As try_load_file(), or throws Exception.
    void load_file(const std::string& path) { try_load_file(path).value(); }

    /// Defines one or more units, which can depend on each other, and returns
    /// the identifiers that had another meaning: none, unless they are
    /// overridden. Without `def`, `base` or `constant`, a unit is the base of a
    /// new dimension.
    Result<std::vector<Redefined>> try_install(Definition);
    /// @copydoc try_install(Definition)
    Result<std::vector<Redefined>> try_install(std::vector<Definition>);
    /// Removes names and symbols that were installed: those of the built-in
    /// database and of files can only be overridden. If a definition hid
    /// another one, that one is in use again. The other identifiers of the unit
    /// remain, as well as units defined just as the removed identifier: they
    /// were other ways to call the same unit.
    Result<std::monostate> try_remove(std::vector<std::string> identifiers);

    /// As try_install(), or throws Exception.
    std::vector<Redefined> install(Definition d) {
        return try_install(std::move(d)).value();
    }

    /// As try_install(), or throws Exception.
    std::vector<Redefined> install(std::vector<Definition> d) {
        return try_install(std::move(d)).value();
    }

    /// As try_remove(), or throws Exception.
    void remove(std::vector<std::string> identifiers) {
        try_remove(std::move(identifiers)).value();
    }

    /// Whether it was installed, and so can be removed.
    bool installed(std::string_view identifier) const;

private:
    struct Empty {};

    explicit System(Empty);
    std::unique_ptr<detail::SystemImpl> impl_;
};

/// @}

}  // namespace udu

/// @cond
template <>
struct std::hash<udu::Unit> {
    UDUPP_API std::size_t operator()(udu::Unit) const noexcept;
};

/// @endcond

#ifdef _MSC_VER
#pragma warning(pop)
#endif
