// Dates as seconds since 1970-01-01 00:00 UTC, without leap seconds.
#pragma once

#include "exact.hpp"

namespace udu::detail {

/// Reads YYYY-MM-DD [HH:MM[:SS[.S]]] [zone] at the start of the text, and
/// writes how much of it was used. Positions of errors refer to the text.
Result<Fraction> read_date(std::string_view, Calendar, std::size_t& used);

/// The instant in UTC and in the standard calendar, as short as possible:
/// 1970-01-01, 1970-01-01 12:00, 1970-01-01 12:00:30.5
std::string date_text(Fraction seconds);

}  // namespace udu::detail
