// The udu++ grammar. See docs/grammar.md for the rules (G1, T1...).
#pragma once

#include "core.hpp"

#include <functional>

namespace udu::detail {

using Resolver = std::function<Result<Word>(std::string_view word)>;

/// The word without its final digits: "m" for "m2".
std::string_view without_digits(std::string_view word);

/// Reads a whole unit expression. Errors carry the position in `text`.
Result<Expression> parse_expression(SystemImpl&, std::string_view text,
                                    const Resolver&, ParseOptions = {});

/// Whether the grammar reads the text as exactly one identifier.
bool is_identifier(std::string_view);

/// Length of the unsigned number at the start of the text, or 0.
std::size_t scan_number(std::string_view);

/// First invalid byte, or npos.
std::size_t find_invalid_utf8(std::string_view);

}  // namespace udu::detail
