// Identifiers and their definitions.
#pragma once

#include "core.hpp"
#include "parser.hpp"

#include <functional>
#include <map>

namespace udu::detail {

/// Regular English plural, as in udunits2.
std::string plural(std::string_view);
/// The plural in use, or an empty text.
std::string plural_of(const Name&);

/// Null if it has identifiers and a single meaning.
std::optional<Error> check_definition(const Definition&);
/// Turns a base unit into another way to call `id`.
void alias_of(Definition&, const std::string& id);
/// Removes the identifiers for which `gone` is true, in names and in symbols.
void remove_identifiers(Definition&,
                        const std::function<bool(const std::string&)>& gone);

/// An immutable set of units and prefixes, completely resolved.
class Registry {
public:
    using Entries = std::vector<const Entry*>;
    using Prefixes = std::vector<const Prefix*>;

    /// An identifier that is defined already, and the entry that defines it
    /// again without `override_existing`: it should have the same meaning.
    struct Claim {
        std::string text;
        const Entry* entry;
    };

    /// Checks and resolves everything but the claims. If several entries define
    /// the same identifier, it belongs to the last one that overrides it, or
    /// else to the first one.
    static Result<std::shared_ptr<const Registry>> build(SystemImpl&,
                                                         Entries units,
                                                         Prefixes prefixes);

    Result<Word> word(SystemImpl& s, std::string_view text) const {
        return const_cast<Registry*>(this)->resolve_word(
            s, text);  // everything is resolved already
    }

    Lookup lookup(std::string_view identifier) const;
    /// The first symbol of a unit, with that of its prefix: km for kilometres.
    /// The same text if it is a symbol already, or if there is none.
    std::string symbol_for(const std::string& identifier) const;
    /// The first name of a unit, with that of its prefix: kilometer for km. The
    /// same text if it is a name already, or if there is none.
    std::string name_for(const std::string& identifier) const;

    /// The first unit with a symbol that has this meaning, or an empty text.
    std::string_view name_of(const Canon*) const;

    /// The definitions in use, with the identifiers that belong to each one.
    const Entries& entries() const { return entries_; }

    /// All the definitions, as they were given.
    const Entries& sources() const { return sources_; }

    const std::vector<Claim>& claims() const { return claims_; }

    const Prefixes& prefixes() const { return prefixes_; }

private:
    enum class State {
        pending,
        active,
        done
    };

    struct Item {
        const Entry* entry;
        State state = State::pending;
        const Canon* canon = nullptr;
    };

    struct PrefixItem {
        const Prefix* prefix;
        Magnitude value;
    };

    struct PrefixText {
        std::string text;  ///< lower case for names
        std::size_t index;
        const std::string* original;
    };

    /// Identifiers of each unit that belong to another one.
    using Lost =
        std::unordered_map<std::size_t, std::unordered_set<std::string>>;

    struct Spelling {
        std::string folded, text;
    };

    struct Reading {
        std::optional<std::size_t> item, hidden;
        const PrefixText* prefix = nullptr;
        bool companion = false;
    };

    std::optional<Error> add_prefixes();
    std::optional<Error> add_units(SystemImpl&);
    bool take(const std::string& text, std::size_t owner, std::size_t item,
              Lost&);
    std::optional<Error> add_symbol(const std::string&, std::size_t item,
                                    Lost&);
    std::optional<Error> add_name(const std::string&, std::size_t item, Lost&);
    void rewrite_entries(SystemImpl&, const Lost&);
    std::optional<Error> resolve_item(SystemImpl&, Item&);
    std::optional<Error> check_final_digits() const;
    Result<Word> resolve_word(SystemImpl&, std::string_view word);
    Result<const Symbol*> resolve(SystemImpl&, std::string_view identifier);
    const Symbol* name_difference(SystemImpl&, const Item&,
                                  const PrefixText* prefix, const Canon&);
    std::optional<std::size_t> find_exact(std::string_view) const;
    Reading read(std::string_view identifier) const;
    std::string suggest(std::string_view identifier) const;

    Entries sources_, entries_;
    std::vector<Claim> claims_;
    Prefixes prefixes_;
    std::vector<Item> items_;
    std::vector<PrefixItem> prefix_items_;
    std::vector<PrefixText> prefix_names_, prefix_symbols_;  ///< longest first
    std::unordered_map<std::string, std::size_t> exact_;
    std::unordered_map<const Canon*, std::string_view> named_;
    std::vector<Spelling> spellings_;  ///< for suggestions
    std::unordered_map<std::string, std::size_t>
        folded_;  ///< names in lower case
    int depth_ = 0;
    bool built_ = false;
};

// ---- Database files ----

struct Database {
    std::vector<Definition> units;
    std::vector<Prefix> prefixes;
    std::vector<std::string> imports;  ///< only in XML
};

/// Reads the YAML subset or the XML of udunits2, whichever the text is.
Result<Database> read_database(std::string_view text,
                               const std::string& origin);

/// A function, so that a global System can use it before the variables of other
/// files are initialised.
std::string_view builtin_database();

}  // namespace udu::detail
