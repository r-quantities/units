// System: reading units, and changes to their definitions.
#include "parser.hpp"
#include "registry.hpp"

#include <algorithm>
#include <fstream>
#include <set>
#include <sstream>

namespace udu {

namespace detail {

SystemImpl::~SystemImpl() = default;

namespace {

using Units = Registry::Entries;

/// The origin of what is installed, neither built-in nor from a file.
constexpr const char* user = "user";

bool same_letters(const std::string& a, const std::string& b) {
    auto lower = [](char c) {
        return c >= 'A' && c <= 'Z' ? static_cast<char>(c + 32) : c;
    };
    return std::equal(a.begin(), a.end(), b.begin(), b.end(),
                      [&](char x, char y) { return lower(x) == lower(y); });
}

/// Removes a symbol or a name, with its singular and its plural. A name is also
/// found in any other case with `fold`.
bool drop(Definition& d, const std::string& id, bool fold) {
    auto is_symbol = [&](const std::string& s) {
        return s == id;
    };
    auto is_name = [&](const Name& n) {
        const std::string &one = n.singular, many = plural_of(n);
        return one == id || many == id ||
               (fold && (same_letters(one, id) || same_letters(many, id)));
    };
    const std::size_t before = d.symbols.size() + d.names.size();
    std::erase_if(d.symbols, is_symbol);
    std::erase_if(d.names, is_name);
    return d.symbols.size() + d.names.size() != before;
}

/// Gives the names and symbols of `from` to `to` as well.
void merge(const Definition& from, Definition& to) {
    auto add = [](const auto& in, auto& out) {
        for (const auto& s : in)
            if (std::find(out.begin(), out.end(), s) == out.end())
                out.push_back(s);
    };
    add(from.names, to.names);
    add(from.symbols, to.symbols);
    to.override_existing |= from.override_existing;
}

/// The definition of `id` with that origin, and whether it is in another case.
std::pair<const Entry*, bool> find_from(const Units& units,
                                        const std::string& id,
                                        const std::string& origin) {
    const Entry* found = nullptr;
    for (bool fold : {false, true}) {
        for (const Entry* e : units) {
            Definition d = e->definition;
            if (e->origin == origin && drop(d, id, fold) &&
                (!found || d.override_existing))
                found = e;
        }
        if (found)
            return {found, fold};
    }
    return {nullptr, false};
}

/// Removes `id` from the definitions with that origin, which are not modified,
/// but replaced by copies. With `keep_aliases`, if other units are defined just
/// as `id`, they were other ways to call the same unit, and they become part of
/// it.
bool remove_from(SystemImpl& system, Units& units, const std::string& id,
                 const std::string& origin, bool keep_aliases) {
    const auto [used, fold] = find_from(units, id, origin);
    if (!used)
        return false;
    const Entry* const entry = used;
    const bool any_case = fold;
    // Only of the same origin: the rest go on with what `id` means now.
    auto is_alias = [&](const Entry* e) {
        return keep_aliases && e != entry && e->origin == origin &&
               e->definition.def == id;
    };
    Units out;
    for (const Entry* e : units) {
        if (is_alias(e))
            continue;
        Entry copy = *e;
        if (e->origin != origin || !drop(copy.definition, id, any_case)) {
            out.push_back(e);
            continue;
        }
        if (e == entry)
            for (const Entry* other : units)
                if (is_alias(other))
                    merge(other->definition, copy.definition);
        drop(copy.definition, id, any_case);
        if (copy.definition.names.empty() && copy.definition.symbols.empty())
            continue;
        system.entry_pool.push_back(std::move(copy));
        out.push_back(&system.entry_pool.back());
    }
    units = std::move(out);
    return true;
}

/// Leaves in `e` only the identifiers that have to be kept. Those that can be
/// read already as a prefixed unit, or defined with the same origin, are only
/// claims.
void separate_known(const Registry& current, Entry& e,
                    std::vector<Registry::Claim>& claims,
                    std::deque<Entry>& pool) {
    const Entry given = e;
    const Entry* whole = nullptr;
    std::string known;
    remove_identifiers(e.definition, [&](const std::string& id) {
        const Lookup l = current.lookup(id);
        if (!l.entry || (l.prefix.empty() && l.entry->origin != e.origin))
            return false;
        if (!whole)
            whole = &pool.emplace_back(given);
        claims.push_back({id, whole});
        known = id;
        return true;
    });
    if (!known.empty() && !e.definition.base.empty())
        alias_of(e.definition, known);
}

/// Once each name and symbol.
void remove_repeated(Definition& d) {
    auto once = [](auto& list, auto repeated) {
        auto out = list;
        out.clear();
        for (auto& x : list)
            if (std::find(out.begin(), out.end(), x) == out.end() &&
                !repeated(x))
                out.push_back(std::move(x));
        list = std::move(out);
    };
    once(d.symbols, [](const std::string&) { return false; });
    once(d.names, [&](const Name& n) {
        return n.plural == "" && std::find(d.symbols.begin(), d.symbols.end(),
                                           n.singular) != d.symbols.end();
    });
}

/// The unit of a text with the definitions of `registry`.
Result<Unit> read(SystemImpl& system, const Registry& registry,
                  const std::string& text, bool strict = false) {
    auto word = [&](std::string_view id) {
        return registry.word(system, id);
    };
    auto e = parse_expression(system, text, word, {Calendar::standard, strict});
    if (!e)
        return e.error();
    auto node = system.intern(*e);
    if (!node)
        return node.error();
    return Access::unit(*node);
}

std::optional<Error> check_claim(SystemImpl& system, const Registry& next,
                                 const Registry::Claim& claim) {
    const Definition& d = claim.entry->definition;
    auto now = read(system, next, claim.text);
    if (!now)
        return now.error();
    bool same = false;
    if (d.def.empty()) {
        const Lookup l = next.lookup(claim.text);
        same = l.entry && l.prefix.empty() &&
               l.entry->definition.base == d.base &&
               l.entry->definition.constant == d.constant &&
               l.entry->definition.dimensionless == d.dimensionless;
    } else {
        auto wanted = read(system, next, d.def, d.strict);
        if (!wanted)
            return wanted.error();
        same = *now == *wanted;
    }
    if (same)
        return std::nullopt;
    return error(Errc::already_defined,
                 "'" + claim.text + "' is already read as " + describe(*now) +
                     ". Only a definition with 'override' can change it.");
}

/// Leaves in `p` only what is not a prefix with the same value yet.
void remove_known(const Registry& current, Prefix& p) {
    auto value = [](const Prefix& x) {
        return from_decimal(read_decimal(x.value));
    };
    for (const Prefix* old : current.prefixes()) {
        auto drop = [&](std::vector<std::string>& from,
                        const std::vector<std::string>& known) {
            auto is_known = [&](const std::string& s) {
                return std::find(known.begin(), known.end(), s) != known.end();
            };
            if (std::any_of(from.begin(), from.end(), is_known) &&
                value(p) == value(*old))
                std::erase_if(from, is_known);
        };
        drop(p.names, old->names);
        drop(p.symbols, old->symbols);
    }
}

/// What changes at once. Units are either defined or removed.
struct Changes {
    std::vector<Prefix> prefixes;
    std::vector<Entry> units;
    std::vector<std::string> removed;
};

/// What can be read already keeps its meaning. To define it again with the same
/// meaning has no effect, and with another one is an error, unless the
/// definition overrides it. Each origin has at most one definition of each
/// identifier; those that are not in use are kept, in case the others are
/// removed. Returns the installed identifiers that had another meaning.
Result<std::vector<Redefined>> commit(SystemImpl& system, Changes changes) {
    std::lock_guard editing(system.editing);
    std::shared_ptr<const Registry> current;
    {
        std::shared_lock lock(system.registry_lock);
        current = system.registry;
    }
    auto units = current->sources();
    auto prefixes = current->prefixes();
    std::vector<Registry::Claim> claims;
    std::set<const Entry*> added;
    std::vector<Redefined> before;
    for (Prefix& p : changes.prefixes) {
        const bool empty = p.names.empty() && p.symbols.empty();
        remove_known(*current, p);
        if (!empty && p.names.empty() && p.symbols.empty())
            continue;
        system.prefix_pool.push_back(std::move(p));
        prefixes.push_back(&system.prefix_pool.back());
    }
    for (Entry& e : changes.units) {
        Definition& d = e.definition;
        if (auto invalid = check_definition(d))
            return *invalid;
        remove_repeated(d);
        if (e.origin == user && d.override_existing)
            remove_identifiers(d, [&](const std::string& id) {
                if (auto u = read(system, *current, id))
                    before.push_back({id, *u});
                return false;
            });
        if (d.override_existing)
            remove_identifiers(d, [&](const std::string& id) {
                if (current->lookup(id).entry)
                    remove_from(system, units, id, e.origin, false);
                return false;
            });
        else
            separate_known(*current, e, claims, system.entry_pool);
        if (d.names.empty() && d.symbols.empty())
            continue;
        system.entry_pool.push_back(std::move(e));
        units.push_back(&system.entry_pool.back());
        added.insert(units.back());
    }
    for (const std::string& id : changes.removed) {
        if (remove_from(system, units, id, user, true))
            continue;
        const Lookup known = current->lookup(id);
        if (known.entry &&
            (!known.prefix.empty() || known.entry->origin != user))
            return error(Errc::not_installed,
                         "'" + id +
                             "' was not installed, and cannot be removed. Only "
                             "a definition with 'override' can change it.");
        return error(Errc::unknown_identifier,
                     "There is no unit '" + id + "' to remove.");
    }
    auto next = Registry::build(system, std::move(units), std::move(prefixes));
    if (!next)
        return next.error();
    for (const Registry::Claim& claim : (*next)->claims())
        if (added.contains(claim.entry))
            claims.push_back(claim);
    for (const Registry::Claim& claim : claims)
        if (auto e = check_claim(system, **next, claim))
            return *e;
    auto is_same = [&](const Redefined& r) {
        auto now = read(system, **next, r.identifier);
        return now && *now == r.before;
    };
    std::erase_if(before, is_same);
    std::unique_lock lock(system.registry_lock);
    system.registry = *next;
    for (auto& cache : system.cache)
        cache.clear();
    system.word_cache.clear();
    return before;
}

void add_changes(Database db, const std::string& origin, Changes& out) {
    for (Prefix& p : db.prefixes)
        out.prefixes.push_back(std::move(p));
    for (Definition& d : db.units)
        out.units.push_back({std::move(d), origin});
}

/// The errors say which file they come from.
Result<std::monostate> commit_file(SystemImpl& system, Changes changes,
                                   const std::string& origin) {
    auto done = commit(system, std::move(changes));
    if (done)
        return std::monostate{};
    Error e = done.error();
    e.message = origin + ": " + e.message;
    return e;
}

std::optional<Error> read_file(const std::string& path, int depth,
                               Changes& out) {
    if (depth > 10)
        return error(Errc::invalid_database,
                     path + ": too many nested imports");
    std::ifstream file(path, std::ios::binary);
    std::ostringstream text;
    // An empty file is an error for <<
    if (!file || (file.peek() != EOF && !(text << file.rdbuf())))
        return error(Errc::invalid_database, "Cannot read '" + path + "'.");
    auto db = read_database(text.str(), path);
    if (!db)
        return db.error();
    std::size_t slash = path.find_last_of("/\\");
    for (const std::string& import : db->imports) {
        bool absolute =
            !import.empty() && (import[0] == '/' || import[0] == '\\' ||
                                import.substr(1, 1) == ":");
        std::string target = absolute || slash == std::string::npos
                                 ? import
                                 : path.substr(0, slash + 1) + import;
        if (auto e = read_file(target, depth + 1, out))
            return e;
    }
    add_changes(*db, path, out);
    return std::nullopt;
}

}  // namespace
}  // namespace detail

System::System(Empty) : impl_(std::make_unique<detail::SystemImpl>()) {
    impl_->registry = std::make_shared<detail::Registry>();
}

System::System() : System(Empty{}) {
    try_load(detail::builtin_database(), "built-in").value();
}

System System::empty() {
    return System(Empty{});
}

System::System(System&&) noexcept = default;
System& System::operator=(System&&) noexcept = default;
System::~System() = default;

Result<Unit> System::try_parse(std::string_view text,
                               ParseOptions options) const {
    detail::SystemImpl& s = *impl_;
    const bool cached = options.calendar == Calendar::standard;
    auto& cache = s.cache[options.strict];
    std::string key(text);
    if (cached) {
        std::shared_lock lock(s.registry_lock);
        if (auto i = cache.find(key); i != cache.end())
            return detail::Access::unit(i->second);
    }
    std::shared_ptr<const detail::Registry> registry;
    {
        std::shared_lock lock(s.registry_lock);
        registry = s.registry;
    }
    std::vector<std::pair<std::string, detail::Word>> found;
    auto resolve = [&](std::string_view id) -> Result<detail::Word> {
        std::string name(id);
        {
            std::shared_lock lock(s.registry_lock);
            if (auto i = s.word_cache.find(name);
                i != s.word_cache.end() && s.registry == registry)
                return i->second;
        }
        auto word = registry->word(s, id);
        if (word)
            found.emplace_back(std::move(name), *word);
        return word;
    };
    auto e = detail::parse_expression(s, text, resolve, options);
    if (!e)
        return e.error();
    auto node = s.intern(*e);
    if (!node)
        return node.error();
    std::unique_lock lock(s.registry_lock);
    if (s.registry == registry) {  // unless it was edited meanwhile
        if (cached)
            cache.emplace(std::move(key), *node);
        for (auto& [name, word] : found)
            s.word_cache.emplace(std::move(name), word);
    }
    return detail::Access::unit(*node);
}

namespace {
std::shared_ptr<const detail::Registry> registry_of(
    const detail::SystemImpl& s) {
    std::shared_lock lock(s.registry_lock);
    return s.registry;
}
}  // namespace

Lookup System::lookup(std::string_view identifier) const {
    return registry_of(*impl_)->lookup(identifier);
}

std::vector<Entry> System::entries() const {
    std::vector<Entry> out;
    for (const Entry* e : registry_of(*impl_)->entries())
        out.push_back(*e);
    return out;
}

std::vector<Prefix> System::prefixes() const {
    std::vector<Prefix> out;
    for (const Prefix* p : registry_of(*impl_)->prefixes())
        out.push_back(*p);
    return out;
}

Result<std::monostate> System::try_load(std::string_view text,
                                        std::string origin) {
    auto db = detail::read_database(text, origin);
    if (!db)
        return db.error();
    if (!db->imports.empty())
        return detail::error(
            Errc::invalid_database,
            origin + ": imports are only available when loading a file");
    detail::Changes changes;
    detail::add_changes(*db, origin, changes);
    return detail::commit_file(*impl_, std::move(changes), origin);
}

Result<std::monostate> System::try_load_file(const std::string& path) {
    detail::Changes changes;
    if (auto e = detail::read_file(path, 0, changes))
        return *e;
    return detail::commit_file(*impl_, std::move(changes), path);
}

Result<std::vector<Redefined>> System::try_install(Definition d) {
    std::vector<Definition> one;
    one.push_back(std::move(d));
    return try_install(std::move(one));
}

Result<std::vector<Redefined>> System::try_install(
    std::vector<Definition> definitions) {
    detail::Changes changes;
    for (Definition& d : definitions) {
        if (d.def.empty() && d.base.empty() && d.constant.empty())
            d.base = "new dimension " + std::to_string(++impl_->new_dimensions);
        changes.units.push_back({std::move(d), detail::user});
    }
    return detail::commit(*impl_, std::move(changes));
}

Result<std::monostate> System::try_remove(
    std::vector<std::string> identifiers) {
    detail::Changes changes;
    changes.removed = std::move(identifiers);
    auto done = detail::commit(*impl_, std::move(changes));
    if (!done)
        return done.error();
    return std::monostate{};
}

bool System::installed(std::string_view identifier) const {
    const auto registry = registry_of(*impl_);
    return detail::find_from(registry->sources(), std::string(identifier),
                             detail::user)
               .first != nullptr;
}

namespace {

/// Writes each factor with what `word_for` gives for its identifier.
Unit rewrite(Unit u,
             std::string (detail::Registry::*word_for)(const std::string&)
                 const) {
    if (!u)
        return u;
    const detail::Node* node = detail::Access::node(u);
    const detail::Expression& e = node->expression;
    detail::SystemImpl& system = *node->system;
    const auto registry = registry_of(system);
    auto symbol = [&](const detail::Symbol* s) {
        auto word =
            registry->word(system, (registry.get()->*word_for)(s->text));
        return word && word->symbol->canon == s->canon ? word->symbol : s;
    };
    detail::Expression out;
    if (e.is_point()) {
        // As they were written, unless they are just a name.
        if (e.factors.empty() || node->text != e.factors[0].symbol->text)
            return u;
        out.factors.push_back({symbol(e.factors[0].symbol), 1});
    } else {
        out.coefficient = e.coefficient;
        for (const detail::Factor& f : e.factors) {
            detail::Expression factor;
            factor.factors.push_back({symbol(f.symbol), 1});
            auto next = detail::combine(out, factor, f.exp);
            if (!next)
                return u;
            out = std::move(*next);
        }
    }
    auto result = system.intern(std::move(out));
    return result && (*result)->canon == node->canon
               ? detail::Access::unit(*result)
               : u;
}

}  // namespace

Unit with_symbols(Unit u) {
    return rewrite(u, &detail::Registry::symbol_for);
}

Unit with_names(Unit u) {
    return rewrite(u, &detail::Registry::name_for);
}

Unit named(Unit u) {
    if (!u || u.str() == "1" || u.kind() != Kind::linear)
        return u;
    const detail::Node* node = detail::Access::node(u);
    const auto registry = registry_of(*node->system);
    const std::string_view name = registry->name_of(node->canon);
    if (name.empty())
        return u;
    auto word = registry->word(*node->system, name);
    if (!word || word->symbol->canon != node->canon)
        return u;
    detail::Expression e;
    e.factors.push_back({word->symbol, 1});
    auto result = node->system->intern(std::move(e));
    return result ? detail::Access::unit(*result) : u;
}

#define UDUPP_TEXT_(major, minor, patch) #major "." #minor "." #patch
#define UDUPP_TEXT(major, minor, patch) UDUPP_TEXT_(major, minor, patch)

const char* version() noexcept {
    return UDUPP_TEXT(UDUPP_VERSION_MAJOR, UDUPP_VERSION_MINOR,
                      UDUPP_VERSION_PATCH) UDUPP_VERSION_SUFFIX;
}

}  // namespace udu
