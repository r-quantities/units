#include "registry.hpp"

#include "parser.hpp"

#include <algorithm>
#include <array>
#include <unordered_set>

namespace udu::detail {

namespace {

std::string lower(std::string_view s) {
    std::string out(s);
    for (char& c : out)
        if (c >= 'A' && c <= 'Z')
            c = static_cast<char>(c + 32);
    return out;
}

std::string quoted(std::string_view s) {
    return "'" + std::string(s) + "'";
}

std::string label(const Definition& d) {
    if (!d.names.empty())
        return d.names[0].singular;
    return d.symbols.empty() ? "" : d.symbols[0];
}

constexpr std::size_t longest_suggestion = 40;

/// Edit distance counting swaps of neighbours, up to `limit` (then limit + 1).
std::size_t distance(std::string_view a, std::string_view b,
                     std::size_t limit) {
    if (a.size() > b.size())
        std::swap(a, b);
    if (b.size() - a.size() > limit || b.size() > longest_suggestion)
        return limit + 1;
    std::array<std::size_t, longest_suggestion + 1> before{}, last{}, row{};
    for (std::size_t j = 0; j <= b.size(); ++j)
        last[j] = j;
    for (std::size_t i = 1; i <= a.size(); ++i) {
        std::size_t best = row[0] = i;
        for (std::size_t j = 1; j <= b.size(); ++j) {
            row[j] = std::min({last[j] + 1, row[j - 1] + 1,
                               last[j - 1] + (a[i - 1] != b[j - 1])});
            if (i > 1 && j > 1 && a[i - 1] == b[j - 2] && a[i - 2] == b[j - 1])
                row[j] = std::min(row[j], before[j - 2] + 1);
            best = std::min(best, row[j]);
        }
        if (best > limit + 1)
            return limit + 1;  // a swap can recover one
        before = last;
        last = row;
    }
    return std::min(last[b.size()], limit + 1);
}

}  // namespace

std::string plural(std::string_view s) {
    std::string out(s);
    if (s.size() == 1)
        return out + "s";
    char last = s.back(), previous = s[s.size() - 2];
    if (last == 'y') {
        if (std::string_view("aeiou").find(previous) != std::string_view::npos)
            return out + "s";
        out.pop_back();
        return out + "ies";
    }
    bool sibilant = last == 's' || last == 'x' || last == 'z' ||
                    (last == 'h' && (previous == 'c' || previous == 's'));
    return out + (sibilant ? "es" : "s");
}

std::string plural_of(const Name& n) {
    return n.plural ? *n.plural : n.singular.empty() ? "" : plural(n.singular);
}

// ---- Building ----

Result<std::shared_ptr<const Registry>> Registry::build(SystemImpl& system,
                                                        Entries units,
                                                        Prefixes prefixes) {
    auto r = std::make_shared<Registry>();
    r->sources_ = units;
    r->entries_ = std::move(units);
    r->prefixes_ = std::move(prefixes);
    if (auto e = r->add_prefixes())
        return *e;
    if (auto e = r->add_units(system))
        return *e;
    for (Item& item : r->items_)
        if (auto e = r->resolve_item(system, item))
            return *e;
    if (auto e = r->check_final_digits())
        return *e;
    for (const Item& item : r->items_) {
        const auto& symbols = item.entry->definition.symbols;
        if (!symbols.empty() && !item.canon->is_point())
            r->named_.emplace(item.canon, symbols[0]);
    }
    r->built_ = true;
    return std::shared_ptr<const Registry>(std::move(r));
}

std::string_view Registry::name_of(const Canon* c) const {
    auto i = named_.find(c);
    return i == named_.end() ? std::string_view() : i->second;
}

std::optional<Error> Registry::add_prefixes() {
    std::unordered_set<std::string> seen_names, seen_symbols;
    for (const Prefix* p : prefixes_) {
        std::string name = quoted(!p->names.empty()     ? p->names[0]
                                  : !p->symbols.empty() ? p->symbols[0]
                                                        : "");
        if (p->names.empty() && p->symbols.empty())
            return error(Errc::invalid_database,
                         "A prefix needs a name or a symbol.");
        Decimal value;
        if (p->value.empty() || scan_number(p->value) != p->value.size() ||
            (value = read_decimal(p->value)).status != Decimal::Status::ok)
            return error(Errc::invalid_database,
                         "The value of the prefix " + name +
                             " must be a positive number.");
        auto add = [&](const std::vector<std::string>& from,
                       std::vector<PrefixText>& to,
                       std::unordered_set<std::string>& seen,
                       bool fold) -> std::optional<Error> {
            for (const std::string& text : from) {
                if (!is_identifier(text))
                    return error(Errc::invalid_database,
                                 quoted(text) + " cannot be used as a prefix.");
                PrefixText t{fold ? lower(text) : text, prefix_items_.size(),
                             &text};
                if (!seen.insert(t.text).second)
                    return error(
                        Errc::already_defined,
                        "The prefix " + quoted(text) + " is defined twice.");
                to.push_back(std::move(t));
            }
            return std::nullopt;
        };
        if (auto e = add(p->names, prefix_names_, seen_names, true))
            return e;
        if (auto e = add(p->symbols, prefix_symbols_, seen_symbols, false))
            return e;
        prefix_items_.push_back({p, from_decimal(value)});
    }
    auto longer = [](const PrefixText& a, const PrefixText& b) {
        return a.text.size() > b.text.size();
    };
    std::stable_sort(prefix_names_.begin(), prefix_names_.end(), longer);
    std::stable_sort(prefix_symbols_.begin(), prefix_symbols_.end(), longer);
    return std::nullopt;
}

std::optional<Error> check_definition(const Definition& d) {
    auto invalid = [](std::string message) {
        return error(Errc::invalid_database, std::move(message));
    };
    if (d.names.empty() && d.symbols.empty())
        return invalid("A unit needs a name or a symbol.");
    const std::string name = quoted(label(d));
    int meanings = !d.def.empty();
    meanings += !d.base.empty();
    meanings += !d.constant.empty();
    if (meanings != 1)
        return invalid("The unit " + name +
                       " needs either a definition or a dimension.");
    if (!d.constant.empty() && d.constant != "pi")
        return invalid("Unknown constant " + quoted(d.constant) +
                       ": only 'pi' is available.");
    if (d.dimensionless && d.base.empty())
        return invalid("Only base units can be marked as dimensionless, not " +
                       name + ".");
    return std::nullopt;
}

void alias_of(Definition& d, const std::string& id) {
    d.def = id;
    d.base.clear();
    d.dimensionless = false;
}

void remove_identifiers(Definition& d,
                        const std::function<bool(const std::string&)>& gone) {
    std::vector<Name> names;
    for (const Name& n : d.names) {
        const std::string many = plural_of(n);
        const bool keep = !n.singular.empty() && !gone(n.singular);
        const bool keep_plural = !many.empty() && !gone(many);
        if (keep)
            names.push_back(keep_plural ? n : Name(n.singular, ""));
        else if (keep_plural)
            names.emplace_back(many, "");
    }
    d.names = std::move(names);
    std::erase_if(d.symbols, gone);
}

namespace {

bool has_symbol(const Definition& d, const std::string& text) {
    return std::find(d.symbols.begin(), d.symbols.end(), text) !=
           d.symbols.end();
}

}  // namespace

/// Decides who keeps an identifier of `owner` that `item` defines again: true
/// if it is `item`.
bool Registry::take(const std::string& text, std::size_t owner,
                    std::size_t item, Lost& lost) {
    if (entries_[item]->definition.override_existing) {
        lost[owner].insert(text);
        return true;
    }
    if (lost[item].insert(text).second)
        claims_.push_back({text, entries_[item]});
    return false;
}

std::optional<Error> Registry::add_symbol(const std::string& text,
                                          std::size_t item, Lost& lost) {
    if (!is_identifier(text))
        return error(Errc::invalid_database,
                     quoted(text) +
                         " cannot name a unit: it must be a single " +
                         "word that does not start with a digit.");
    auto [at, added] = exact_.try_emplace(text, item);
    if (!added && at->second != item && take(text, at->second, item, lost))
        at->second = item;
    return std::nullopt;
}

/// A name is also found in any other case.
std::optional<Error> Registry::add_name(const std::string& text,
                                        std::size_t item, Lost& lost) {
    if (auto e = add_symbol(text, item, lost))
        return e;
    auto [at, added] = folded_.try_emplace(lower(text), item);
    const std::size_t owner = at->second;
    if (added || owner == item)
        return std::nullopt;
    if (!take(text, owner, item, lost)) {
        exact_[text] = owner;
        return std::nullopt;
    }
    at->second = item;
    // The owner may spell it in another case: it loses that spelling as well.
    for (auto i = exact_.begin(); i != exact_.end();) {
        if (i->second == owner && lower(i->first) == at->first &&
            !has_symbol(entries_[owner]->definition, i->first)) {
            lost[owner].insert(i->first);
            i = exact_.erase(i);
        } else {
            ++i;
        }
    }
    return std::nullopt;
}

/// Replaces the entries that lost identifiers by copies in the pool of the
/// system, or drops them if none is left.
void Registry::rewrite_entries(SystemImpl& system, const Lost& lost) {
    std::vector<std::size_t> index(entries_.size());
    Entries kept;
    for (std::size_t i = 0; i < entries_.size(); ++i) {
        index[i] = kept.size();
        auto l = lost.find(i);
        if (l == lost.end()) {
            kept.push_back(entries_[i]);
            continue;
        }
        Entry copy = *entries_[i];
        Definition& d = copy.definition;
        remove_identifiers(
            d, [&](const std::string& s) { return l->second.contains(s); });
        if (d.names.empty() && d.symbols.empty())
            continue;
        if (!d.base.empty() && !d.override_existing)
            alias_of(d, *l->second.begin());
        system.entry_pool.push_back(std::move(copy));
        kept.push_back(&system.entry_pool.back());
    }
    entries_ = std::move(kept);
    for (auto& [text, item] : exact_)
        item = index[item];
    for (auto& [text, item] : folded_)
        item = index[item];
}

std::optional<Error> Registry::add_units(SystemImpl& system) {
    Lost lost;
    for (std::size_t i = 0; i < entries_.size(); ++i) {
        const Definition& d = entries_[i]->definition;
        if (auto e = check_definition(d))
            return e;
        for (const Name& n : d.names) {
            const std::string many = plural_of(n);
            if (auto e = add_name(n.singular, i, lost))
                return e;
            if (many.empty())
                continue;
            if (auto e = add_name(many, i, lost))
                return e;
        }
        for (const std::string& s : d.symbols)
            if (auto e = add_symbol(s, i, lost))
                return e;
    }
    rewrite_entries(system, lost);

    for (const auto& [text, item] : exact_)
        spellings_.push_back({lower(text), text});
    std::unordered_set<std::string> dimensions;
    for (const Entry* e : entries_) {
        items_.push_back({e});
        const std::string& dimension = e->definition.base;
        if (!dimension.empty() && !dimensions.insert(dimension).second)
            return error(
                Errc::already_defined,
                "The dimension " + quoted(dimension) + " has two base units.");
    }
    return std::nullopt;
}

std::optional<Error> Registry::resolve_item(SystemImpl& system, Item& item) {
    const Definition& d = item.entry->definition;
    if (item.state == State::done)
        return std::nullopt;
    if (item.state == State::active)
        return error(
            Errc::circular_definition,
            "The unit " + quoted(label(d)) + " is defined in terms of itself.");
    item.state = State::active;
    Canon c;
    if (!d.base.empty()) {
        c.dimension.push(
            system.intern_base(d.base,
                               d.symbols.empty() ? label(d) : d.symbols[0],
                               d.dimensionless),
            1);
        item.canon = system.intern(std::move(c));
    } else if (!d.constant.empty()) {
        c.magnitude.powers.push(pi_base, 1);
        item.canon = system.intern(std::move(c));
    } else {
        if (++depth_ > 200)
            return error(Errc::invalid_database,
                         "The definition of " + quoted(label(d)) +
                             " depends on too many others.");
        auto word = [&](std::string_view id) {
            return resolve_word(system, id);
        };
        auto e = parse_expression(system, d.def, word,
                                  {Calendar::standard, d.strict});
        --depth_;
        auto canon = e ? system.meaning(*e) : Result<const Canon*>(e.error());
        if (canon) {
            item.canon = *canon;
        } else {
            Error problem = canon.error();
            problem.position = problem.length = 0;
            if (problem.code != Errc::circular_definition)
                problem.message = "In the definition of " + quoted(label(d)) +
                                  ": " + problem.message;
            return problem;
        }
    }
    item.state = State::done;
    return std::nullopt;
}

// ---- Reading identifiers ----

std::optional<std::size_t> Registry::find_exact(std::string_view text) const {
    if (auto i = exact_.find(std::string(text)); i != exact_.end())
        return i->second;
    if (auto i = folded_.find(lower(text)); i != folded_.end())
        return i->second;
    return std::nullopt;
}

/// An exact match wins; then the longest prefix.
Registry::Reading Registry::read(std::string_view text) const {
    Reading r;
    r.item = find_exact(text);
    auto try_prefixes = [&](const std::vector<PrefixText>& list,
                            std::string_view s) {
        for (const PrefixText& p : list) {
            if (s.size() <= p.text.size() || !s.starts_with(p.text))
                continue;
            auto item = find_exact(text.substr(p.text.size()));
            if (!item)
                continue;
            if (!r.item) {
                r.item = item;
                r.prefix = &p;
            } else if (!r.hidden) {
                r.hidden = item;
            }
        }
    };
    try_prefixes(prefix_names_, lower(text));
    try_prefixes(prefix_symbols_, text);
    if (!r.item && text.starts_with(delta)) {
        r = read(text.substr(delta.size()));
        bool point = r.item && !r.companion && items_[*r.item].canon &&
                     items_[*r.item].canon->is_point();
        if (!point)
            return {};
        r.companion = true;
    }
    return r;
}

Lookup Registry::lookup(std::string_view identifier) const {
    Reading r = read(identifier);
    Lookup out;
    if (r.item)
        out.entry = items_[*r.item].entry;
    if (r.hidden)
        out.hidden = items_[*r.hidden].entry;
    if (r.prefix)
        out.prefix = *r.prefix->original;
    return out;
}

std::string Registry::symbol_for(const std::string& text) const {
    const Reading r = read(text);
    if (!r.item)
        return text;
    if (r.companion)
        return std::string(delta) + symbol_for(text.substr(delta.size()));
    const std::string bare = text.substr(r.prefix ? r.prefix->text.size() : 0);
    const Definition* d = &items_[*r.item].entry->definition;
    if (has_symbol(*d, bare))
        return text;
    // celsius is defined as degree_Celsius, whose symbol is °C.
    for (int depth = 0; depth < 10; ++depth) {
        const Reading next = read(d->def);
        if (!next.item || next.prefix || next.companion)
            break;
        d = &items_[*next.item].entry->definition;
    }
    if (d->symbols.empty())
        return text;
    if (!r.prefix)
        return d->symbols[0];
    const std::vector<std::string>& prefix =
        prefix_items_[r.prefix->index].prefix->symbols;
    if (prefix.empty())
        return text;
    // Some symbols take no prefix: m" cannot be read.
    const std::string out = prefix[0] + d->symbols[0];
    return is_identifier(out) ? out : text;
}

std::string Registry::name_for(const std::string& text) const {
    const Reading r = read(text);
    if (!r.item)
        return text;
    if (r.companion)
        return std::string(delta) + name_for(text.substr(delta.size()));
    const std::size_t start = r.prefix ? r.prefix->text.size() : 0;
    std::string prefix = text.substr(0, start), name = text.substr(start);
    const Definition& d = items_[*r.item].entry->definition;
    if (has_symbol(d, name)) {
        if (d.names.empty())
            return text;
        name = d.names[0].singular;
    }
    if (r.prefix) {
        const Prefix& p = *prefix_items_[r.prefix->index].prefix;
        if (std::find(p.symbols.begin(), p.symbols.end(), prefix) !=
            p.symbols.end()) {
            if (p.names.empty())
                return text;
            prefix = p.names[0];
        }
    }
    return prefix + name;
}

/// "CO2" can be a unit, but only if "CO" is not: no definition changes how "m2"
/// is read. Prefixes come last for the same reason, so "mol2" is mol^2 even if
/// there is a unit "ol2".
Result<Word> Registry::resolve_word(SystemImpl& system, std::string_view word) {
    std::string_view identifier = without_digits(word);
    if (identifier.size() != word.size() &&
        (find_exact(word) || (!read(identifier).item && read(word).item)))
        identifier = word;
    auto symbol = resolve(system, identifier);
    if (!symbol)
        return symbol.error();
    return Word{*symbol, identifier.size()};
}

std::optional<Error> Registry::check_final_digits() const {
    for (const auto& [text, item] : exact_) {
        std::string_view stem = without_digits(text);
        if (stem.size() == text.size() || !read(stem).item)
            continue;
        return error(Errc::already_defined,
                     quoted(text) + " cannot name a unit: it is already " +
                         "read as " + quoted(stem) + " to the power of " +
                         text.substr(stem.size()) + ".");
    }
    return std::nullopt;
}

Result<const Symbol*> Registry::resolve(SystemImpl& system,
                                        std::string_view text) {
    // The unit itself must be resolved before its companion
    if (text.starts_with(delta)) {
        Reading inner = read(text.substr(delta.size()));
        if (inner.item)
            if (auto e = resolve_item(system, items_[*inner.item]))
                return *e;
    }
    Reading r = read(text);
    if (!r.item) {
        Error e = error(Errc::unknown_identifier,
                        "Unknown unit " + quoted(text) + ".");
        e.suggestion = suggest(text);
        return e;
    }
    Item& item = items_[*r.item];
    if (auto e = resolve_item(system, item))
        return *e;
    if (r.companion) {
        auto point = resolve(system, text.substr(delta.size()));
        return point ? Result<const Symbol*>((*point)->difference) : point;
    }
    const Canon* canon = item.canon;
    if (r.prefix) {
        auto c = system.scaled(*canon, prefix_items_[r.prefix->index].value);
        if (!c)
            return c.error();
        canon = *c;
    }
    if (!built_)
        return system.loose_symbol(std::string(text), canon);
    return system.intern_symbol(
        std::string(text), canon,
        name_difference(system, item, r.prefix, *canon));
}

/// dB for dBm: the first unit whose meaning is the difference of the level,
/// with the same prefix. Null if there is none.
const Symbol* Registry::name_difference(SystemImpl& system, const Item& level,
                                        const PrefixText* prefix,
                                        const Canon& canon) {
    if (canon.type != Canon::Type::level)
        return nullptr;
    for (const Item& item : items_) {
        if (!item.canon->ratio || item.canon->dimension.size() != 1 ||
            !(item.canon->magnitude == level.canon->magnitude))
            continue;
        const Definition& d = item.entry->definition;
        const std::string text = (prefix ? *prefix->original : "") +
                                 (d.symbols.empty() ? label(d) : d.symbols[0]);
        auto word =
            resolve_word(system, text);  // another unit may have that name
        if (word && word->length == text.size() && word->symbol->canon->ratio &&
            word->symbol->canon->dimension.size() == 1 &&
            word->symbol->canon->magnitude == canon.magnitude)
            return word->symbol;
    }
    return nullptr;
}

/// The same letters in another case (KPA, kPa) or, failing that, the closest
/// spelling.
std::string Registry::suggest(std::string_view text) const {
    if (text.size() > longest_suggestion)
        return "";
    const std::string folded = lower(text);
    const std::size_t limit = text.size() < 3 ? 0 : text.size() < 6 ? 1 : 2;
    std::size_t closest = limit + 1;
    std::string best;
    for (const Spelling& s : spellings_) {
        std::size_t d = distance(folded, s.folded, limit);
        bool tie = d == closest && d <= limit && s.text < best;
        if (d < closest || tie) {
            closest = d;
            best = s.text;
        }
    }
    if (closest == 0)
        return best;
    for (const PrefixText& p : prefix_symbols_) {
        if (!folded.starts_with(lower(p.text)))
            continue;
        std::string_view rest = std::string_view(folded).substr(p.text.size());
        for (const Spelling& s : spellings_)
            if (s.folded == rest && (closest != 0 || p.text + s.text < best)) {
                closest = 0;
                best = p.text + s.text;
            }
    }
    return best;
}

}  // namespace udu::detail
