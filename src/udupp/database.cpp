// Readers of database files: a subset of YAML and the XML of udunits2.
#include "registry.hpp"

#include "parser.hpp"

#include <algorithm>

namespace udu::detail {

namespace {

struct Failure {
    std::size_t line = 0;
    std::string message;
};

std::string_view trim(std::string_view s, std::string_view blanks = " ") {
    std::size_t a = s.find_first_not_of(blanks);
    if (a == std::string_view::npos)
        return {};
    return s.substr(a, s.find_last_not_of(blanks) - a + 1);
}

// ---- YAML subset ----
// Every scalar is text; see docs/database.md

class YamlReader {
public:
    explicit YamlReader(std::string_view text) : text_(text) {}

    bool run(Database& out, Failure& failure) {
        bool ok = read(out);
        failure = {line_, message_};
        return ok;
    }

private:
    using Values = std::vector<std::string>;
    using Record = std::vector<std::pair<std::string, Values>>;
    enum class Section {
        none,
        prefixes,
        units
    };

    bool fail(std::string message) {
        message_ = std::move(message);
        return false;
    }

    bool read(Database& out) {
        Section section = Section::none;
        Record record;
        std::size_t record_line = 0;
        std::vector<std::string> seen, categories;
        auto finish = [&] {
            if (record.empty())
                return true;
            std::size_t here = line_;
            line_ = record_line;
            bool ok = section == Section::units ? add_unit(record, out)
                                                : add_prefix(record, out);
            if (ok)
                line_ = here;
            record.clear();
            return ok;
        };
        while (next_ <= text_.size()) {
            std::string_view line = read_line();
            if (line.find('\t') != std::string_view::npos)
                return fail("tabs are not allowed");
            std::size_t indent = indent_of(line);
            std::string_view body = trim(line);
            if (body.empty() || body[0] == '#')
                continue;
            bool item = body.starts_with("- ");
            std::string key;
            std::string_view rest;
            if (!split_key(item ? body.substr(2) : body, key, rest))
                return fail("expected 'key: value'");
            bool empty = rest.empty() || rest[0] == '#';
            if (indent == 0 && !item) {
                if (!finish())
                    return false;
                if (std::find(seen.begin(), seen.end(), key) != seen.end())
                    return fail("duplicate key '" + key + "'");
                seen.push_back(key);
                if (key == "format") {
                    Values v;
                    if (empty || !value(rest, v))
                        return empty ? fail("missing value") : false;
                    if (v != Values{"1"})
                        return fail("unknown format version");
                    section = Section::none;
                } else if (key == "prefixes" || key == "units") {
                    if (!empty)
                        return fail("'" + key + "' must be followed by a list");
                    section =
                        key == "units" ? Section::units : Section::prefixes;
                } else {
                    return fail("unknown key '" + key + "'");
                }
                continue;
            }
            if (section == Section::units && indent == 2 && !item && empty) {
                if (!finish())
                    return false;
                if (category_.empty() && !out.units.empty())
                    return fail("all the units must be in a category, or none");
                if (std::find(categories.begin(), categories.end(), key) !=
                    categories.end())
                    return fail("duplicate key '" + key + "'");
                categories.push_back(key);
                category_ = key;
                continue;
            }
            if (empty)
                return fail("missing value");
            if (section == Section::none ||
                !((item && indent == 2) ||
                  (!item && indent == 4 && !record.empty())))
                return fail("bad indentation");
            if (item) {
                if (!finish())
                    return false;
                record_line = line_;
            }
            for (const auto& field : record)
                if (field.first == key)
                    return fail("duplicate key '" + key + "'");
            std::string whole(rest);
            std::size_t more = join_lines(whole);
            Values v;
            if (!value(whole, v))
                return false;
            line_ += more;
            record.emplace_back(std::move(key), std::move(v));
        }
        if (!finish())
            return false;
        if (std::find(seen.begin(), seen.end(), "format") == seen.end())
            return fail("missing 'format: 1'");
        return true;
    }

    std::string_view read_line() {
        std::string_view line = peek_line();
        next_ = std::min(text_.find('\n', next_), text_.size()) + 1;
        ++line_;
        return line;
    }

    std::string_view peek_line() const {
        std::size_t end = std::min(text_.find('\n', next_), text_.size());
        std::string_view line = text_.substr(next_, end - next_);
        if (!line.empty() && line.back() == '\r')
            line.remove_suffix(1);
        return line;
    }

    static std::size_t indent_of(std::string_view line) {
        return std::min(line.find_first_not_of(' '), line.size());
    }

    /// A value goes on in the lines that follow if they are indented more than
    /// the keys. Each line break counts as a space. Returns the number of lines
    /// added, which are not counted in line_ yet, so that errors point to the
    /// key.
    std::size_t join_lines(std::string& value) {
        const std::size_t first = line_;
        last_line_ = 0;
        while (next_ <= text_.size()) {
            std::string_view line = peek_line();
            std::string_view body = trim(line);
            if (indent_of(line) <= 4 || body.empty() || body[0] == '#' ||
                line.find('\t') != std::string_view::npos)
                break;
            read_line();
            last_line_ = value.size();
            value += ' ';
            value += body;
        }
        const std::size_t more = line_ - first;
        line_ = first;
        return more;
    }

    static bool split_key(std::string_view s, std::string& key,
                          std::string_view& rest) {
        std::size_t n = 0;
        while (n < s.size() && ((s[n] >= 'a' && s[n] <= 'z') || s[n] == '_'))
            ++n;
        if (n == 0 || n >= s.size() || s[n] != ':' ||
            (n + 1 < s.size() && s[n + 1] != ' '))
            return false;
        key = std::string(s.substr(0, n));
        rest = trim(s.substr(n + 1));
        return true;
    }

    /// What follows a value, from position `i`. A comment ends the value, so it
    /// can only be in its last line.
    bool finished(std::string_view s, std::size_t i, const char* message) {
        std::string_view rest = trim(s.substr(i));
        if (rest.empty())
            return true;
        if (rest[0] != '#' || (s[i] != ' ' && s[i - 1] != ' '))
            return fail(message);
        return s.find('#', i) > last_line_ ||
               fail("a value cannot go on after a comment");
    }

    bool value(std::string_view s, Values& out) {
        std::string v;
        if (s[0] != '[') {
            std::size_t i = 0;
            if (!scalar(s, i, "", v))
                return false;
            out.push_back(std::move(v));
            return finished(s, i, "unexpected text after the value");
        }
        std::size_t i = 1;
        auto skip = [&] {
            while (i < s.size() && s[i] == ' ')
                ++i;
        };
        for (;;) {
            skip();
            if (i >= s.size())
                return fail("the list is not closed");
            if (s[i] == ']' && out.empty())
                break;
            if (!scalar(s, i, ",[]{}", v))
                return false;
            out.push_back(std::move(v));
            v.clear();
            skip();
            if (i < s.size() && s[i] == ']')
                break;
            if (i >= s.size())
                return fail("the list is not closed");
            if (s[i] != ',')
                return fail("expected ',' or ']'");
            ++i;
        }
        return finished(s, i + 1, "unexpected text after the list");
    }

    bool scalar(std::string_view s, std::size_t& i, std::string_view stops,
                std::string& out) {
        out.clear();
        if (char q = s[i]; q == '"' || q == '\'') {
            for (++i;; ++i) {
                if (i >= s.size())
                    return fail("unterminated quote");
                if (s[i] == q) {
                    if (q == '\'' && i + 1 < s.size() && s[i + 1] == q)
                        ++i;
                    else {
                        ++i;
                        return true;
                    }
                } else if (q == '"' && s[i] == '\\') {
                    if (i + 1 >= s.size() ||
                        (s[i + 1] != '"' && s[i + 1] != '\\'))
                        return fail("only \\\" and \\\\ can be escaped");
                    ++i;
                }
                out += s[i];
            }
        }
        bool dash = s[i] == '-' && (i + 1 >= s.size() || s[i + 1] == ' ');
        if (dash || std::string_view("[]{}&*!|>%@`,#?").find(s[i]) !=
                        std::string_view::npos)
            return fail("a value cannot start with '" + std::string(1, s[i]) +
                        "': use quotes");
        std::size_t start = i;
        for (; i < s.size() && stops.find(s[i]) == std::string_view::npos;
             ++i) {
            if (s[i] == '#' && s[i - 1] == ' ')
                break;
            if (s[i] == ':' && (i + 1 >= s.size() || s[i + 1] == ' '))
                return fail("': ' inside a value: use quotes");
        }
        out = std::string(trim(s.substr(start, i - start)));
        return true;
    }

    bool single(const std::string& key, Values& v, std::string& out) {
        if (v.size() != 1 || v[0].empty())
            return fail("'" + key + "' takes one value");
        out = std::move(v[0]);
        return true;
    }

    bool yes_or_no(const std::string& key, Values& v, bool& out) {
        if (v.size() != 1 || (v[0] != "yes" && v[0] != "no"))
            return fail("'" + key + "' must be 'yes' or 'no'");
        out = v[0] == "yes";
        return true;
    }

    bool add_prefix(Record& record, Database& out) {
        Prefix p;
        for (auto& [key, v] : record) {
            if (key == "names")
                p.names = std::move(v);
            else if (key == "symbols")
                p.symbols = std::move(v);
            else if (key == "comment")
                continue;
            else if (key != "value")
                return fail("unknown key '" + key + "' in a prefix");
            else if (!single(key, v, p.value))
                return false;
        }
        out.prefixes.push_back(std::move(p));
        return true;
    }

    /// foot|feet has an irregular plural, and percent| none.
    static Name name(const std::string& s) {
        const std::size_t bar = s.find('|');
        return bar == std::string::npos
                   ? Name(s)
                   : Name(s.substr(0, bar), s.substr(bar + 1));
    }

    bool add_unit(Record& record, Database& out) {
        Definition d;
        for (auto& [key, v] : record) {
            bool ok = true;
            if (key == "names")
                for (const std::string& s : v)
                    d.names.push_back(name(s));
            else if (key == "symbols")
                d.symbols = std::move(v);
            else if (key == "def")
                ok = single(key, v, d.def);
            else if (key == "base")
                ok = single(key, v, d.base);
            else if (key == "constant")
                ok = single(key, v, d.constant);
            else if (key == "description")
                ok = single(key, v, d.description);
            else if (key == "dimensionless")
                ok = yes_or_no(key, v, d.dimensionless);
            else if (key == "override")
                ok = yes_or_no(key, v, d.override_existing);
            else if (key != "comment")
                return fail("unknown key '" + key + "' in a unit");
            if (!ok)
                return false;
        }
        d.category = category_;
        out.units.push_back(std::move(d));
        return true;
    }

    std::string_view text_;
    std::string category_;  // of the units being read
    std::size_t next_ = 0;  // start of the next line
    std::size_t line_ = 0;
    std::size_t last_line_ = 0;  // where the last line of a joined value starts
    std::string message_;
};

// ---- udunits2 XML ----

struct Element {
    std::string name, text;
    std::size_t line = 0;
    std::vector<Element> children;

    const Element* child(std::string_view n) const {
        for (const Element& c : children)
            if (c.name == n)
                return &c;
        return nullptr;
    }

    std::string child_text(std::string_view n) const {
        const Element* c = child(n);
        return c ? c->text : "";
    }
};

/// Elements, text, comments and character references: what the udunits2 files
/// use.
class XmlReader {
public:
    explicit XmlReader(std::string_view text) : s_(text) {}

    bool run(Database& out, Failure& failure) {
        Element root;
        bool ok =
            misc() && element(root, 0) && misc() &&
            (i_ >= s_.size() || fail("unexpected text after the last element"));
        if (ok)
            ok = convert(root, out);
        failure = {line_ ? line_ : current_line(), message_};
        return ok;
    }

private:
    bool fail(std::string message, std::size_t line = 0) {
        if (message_.empty()) {
            message_ = std::move(message);
            line_ = line;
        }
        return false;
    }

    std::size_t current_line() {  // counts only what is new since the last call
        for (; counted_ < std::min(i_, s_.size()); ++counted_)
            lines_ += s_[counted_] == '\n';
        return 1 + lines_;
    }

    bool at(std::string_view t) const {
        return i_ < s_.size() && s_.compare(i_, t.size(), t) == 0;
    }

    static bool blank(char c) {
        return c == ' ' || c == '\t' || c == '\n' || c == '\r';
    }

    void skip_blank() {
        while (i_ < s_.size() && blank(s_[i_]))
            ++i_;
    }

    bool skip_past(std::string_view t) {
        std::size_t end = s_.find(t, i_);
        if (end == std::string_view::npos)
            return fail("expected '" + std::string(t) + "'");
        i_ = end + t.size();
        return true;
    }

    bool misc() {
        for (skip_blank(); at("<?") || at("<!--"); skip_blank())
            if (!skip_past(at("<?") ? "?>" : "-->"))
                return false;
        return true;
    }

    bool element(Element& e, int depth) {
        if (depth > 20)
            return fail("too many nested elements");
        if (!at("<"))
            return fail("expected an element");
        e.line = current_line();
        ++i_;
        std::size_t start = i_;
        while (i_ < s_.size() && !blank(s_[i_]) && s_[i_] != '>' &&
               s_[i_] != '/')
            ++i_;
        e.name = std::string(s_.substr(start, i_ - start));
        if (e.name.empty() || e.name[0] == '!')
            return fail("not supported in XML databases: '<" + e.name + "'");
        for (skip_blank(); !at(">") && !at("/>");
             skip_blank()) {  // attributes carry no information
            while (i_ < s_.size() && s_[i_] != '=' && s_[i_] != '>')
                ++i_;
            ++i_;
            skip_blank();
            if (!at("\"") && !at("'"))
                return fail("malformed attribute");
            char q = s_[i_++];
            if (!skip_past(std::string_view(&q, 1)))
                return false;
        }
        if (at("/>")) {
            i_ += 2;
            return true;
        }
        ++i_;
        while (true) {
            if (i_ >= s_.size())
                return fail("'" + e.name + "' is not closed", e.line);
            if (at("<!--")) {
                if (!skip_past("-->"))
                    return false;
            } else if (at("</")) {
                i_ += 2;
                bool match = at(e.name);
                i_ += match ? e.name.size() : 0;
                skip_blank();
                if (!match || !at(">"))
                    return fail("expected '</" + e.name + ">'");
                ++i_;
                squash(e.text);
                return true;
            } else if (at("<")) {
                if (!element(e.children.emplace_back(), depth + 1))
                    return false;
            } else if (at("&")) {
                if (!reference(e.text))
                    return false;
            } else {
                e.text += s_[i_++];
            }
        }
    }

    bool reference(std::string& out) {
        std::size_t end = s_.find(';', i_);
        if (end == std::string_view::npos || end - i_ > 10)
            return fail("malformed character reference");
        std::string_view r = s_.substr(i_ + 1, end - i_ - 1);
        i_ = end + 1;
        static const std::pair<std::string_view, char> named[] = {
            {"lt", '<'},
            {"gt", '>'},
            {"amp", '&'},
            {"quot", '"'},
            {"apos", '\''}};
        for (const auto& [name, c] : named)
            if (r == name) {
                out += c;
                return true;
            }
        if (r.size() < 2 || r[0] != '#')
            return fail("unknown entity '" + std::string(r) + "'");
        bool hex = r[1] == 'x';
        std::uint32_t c = 0;
        std::string_view digits = r.substr(hex ? 2 : 1);
        for (char d : digits) {
            int v = d >= '0' && d <= '9' ? d - '0'
                    : hex && (d | 32) >= 'a' && (d | 32) <= 'f'
                        ? (d | 32) - 'a' + 10
                        : -1;
            if (v < 0)
                return fail("malformed character reference");
            c = c * (hex ? 16 : 10) + static_cast<std::uint32_t>(v);
        }
        if (digits.empty() || c == 0 || c > 0x10FFFF ||
            (c >= 0xD800 && c < 0xE000))
            return fail("invalid character reference");
        auto put = [&](std::uint32_t b) {
            out += static_cast<char>(b);
        };
        auto tail = [&](int shift) {
            put(0x80 | (c >> shift & 63));
        };
        if (c < 0x80) {
            put(c);
        } else if (c < 0x800) {
            put(0xC0 | c >> 6);
            tail(0);
        } else if (c < 0x10000) {
            put(0xE0 | c >> 12);
            tail(6);
            tail(0);
        } else {
            put(0xF0 | c >> 18);
            tail(12);
            tail(6);
            tail(0);
        }
        return true;
    }

    static void squash(std::string& s) {
        std::string out;
        for (char c : s) {
            if (!blank(c))
                out += c;
            else if (!out.empty() && out.back() != ' ')
                out += ' ';
        }
        if (!out.empty() && out.back() == ' ')
            out.pop_back();
        s = std::move(out);
    }

    // ---- Meaning ----

    bool convert(const Element& root, Database& out) {
        if (root.name != "unit-system")
            return fail("expected 'unit-system'", root.line);
        for (const Element& e : root.children) {
            if (e.name == "import")
                out.imports.push_back(e.text);
            else if (e.name == "prefix")
                convert_prefix(e, out);
            else if (e.name != "unit")
                return fail("unknown element '" + e.name + "'", e.line);
            else if (!convert_unit(e, out))
                return false;
        }
        return true;
    }

    static void convert_prefix(const Element& e, Database& out) {
        Prefix p;
        for (const Element& c : e.children) {
            if (c.name == "name")
                p.names.push_back(c.text);
            if (c.name == "symbol")
                p.symbols.push_back(c.text);
            if (c.name == "value")
                p.value = c.text;
        }
        out.prefixes.push_back(std::move(p));
    }

    static void add_identifiers(const Element& e, Definition& d) {
        bool none = e.child("noplural") != nullptr;
        for (const Element& c : e.children) {
            if (c.name == "symbol")
                d.symbols.push_back(c.text);
            if (c.name != "name")
                continue;
            std::string singular = c.child_text("singular"),
                        many = c.child_text("plural");
            if (none || c.child("noplural"))
                d.names.emplace_back(singular, "");
            else if (many.empty())
                d.names.emplace_back(singular);
            else
                d.names.emplace_back(singular, many);
        }
    }

    bool convert_unit(const Element& e, Database& out) {
        Definition d;
        add_identifiers(e, d);
        d.strict = true;  // as udunits2 reads it
        if (const Element* a = e.child("aliases"))
            add_identifiers(*a, d);
        if (d.names.empty() && d.symbols.empty())
            return fail("a unit needs a name or a symbol", e.line);
        d.def = e.child_text("def");
        d.description = e.child_text("definition");
        if (e.child("base") || e.child("dimensionless")) {
            d.dimensionless = e.child("dimensionless") != nullptr;
            d.base = d.names.empty() ? d.symbols[0] : d.names[0].singular;
            static const std::pair<std::string_view, const char*> si[] = {
                {"meter", "length"},
                {"kilogram", "mass"},
                {"second", "time"},
                {"ampere", "electric_current"},
                {"kelvin", "temperature"},
                {"mole", "amount_of_substance"},
                {"candela", "luminous_intensity"},
                {"radian", "angle"}};
            for (const auto& [unit, dimension] : si)
                if (d.base == unit)
                    d.base = dimension;
        } else if (d.def.empty()) {
            return fail("a unit needs 'def', 'base' or 'dimensionless'",
                        e.line);
        } else if (d.def.size() >= 18 &&
                   std::string_view("3.14159265358979323846264338327950288")
                       .starts_with(d.def)) {
            d.def.clear();  // a decimal approximation cannot be exact
            d.constant = "pi";
        }
        out.units.push_back(std::move(d));
        return true;
    }

    std::string_view s_;
    std::size_t i_ = 0, line_ = 0, counted_ = 0, lines_ = 0;
    std::string message_;
};

/// Whether an XML file says so in its first line.
bool is_latin1(std::string_view text) {
    if (!text.starts_with("<?xml"))
        return false;
    std::string line(text.substr(0, text.find("?>")));
    for (char& c : line)
        if (c >= 'A' && c <= 'Z')
            c = static_cast<char>(c + 32);
    return line.find("iso-8859-1\"") != line.npos ||
           line.find("iso-8859-1'") != line.npos;
}

std::string from_latin1(std::string_view text) {
    std::string out;
    for (char c : text) {
        const auto byte = static_cast<unsigned char>(c);
        if (byte < 0x80) {
            out += c;
        } else {
            out += static_cast<char>(0xC0 | (byte >> 6));
            out += static_cast<char>(0x80 | (byte & 0x3F));
        }
    }
    return out;
}

}  // namespace

Result<Database> read_database(std::string_view text,
                               const std::string& origin) {
    std::string converted;
    if (is_latin1(text)) {
        converted = from_latin1(text);
        text = converted;
    }
    if (text.starts_with("\xEF\xBB\xBF"))
        text.remove_prefix(3);
    if (std::size_t bad = find_invalid_utf8(text);
        bad != std::string_view::npos) {
        auto line =
            1 + std::count(text.begin(),
                           text.begin() + static_cast<std::ptrdiff_t>(bad),
                           '\n');
        return error(Errc::invalid_utf8,
                     origin + ":" + std::to_string(line) + ": invalid UTF-8");
    }
    Database out;
    Failure failure;
    std::size_t first = text.find_first_not_of(" \t\r\n");
    bool xml = first != std::string_view::npos && text[first] == '<';
    if (xml ? XmlReader(text).run(out, failure)
            : YamlReader(text).run(out, failure))
        return out;
    return error(
        Errc::invalid_database,
        origin + ":" + std::to_string(failure.line) + ": " + failure.message);
}

}  // namespace udu::detail
