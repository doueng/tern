//! Colours: a lexer per language that reads one line given the state at
//! its start (inside a string or a block comment), so drawing a screen
//! lexes only the lines shown plus the states above them, cached per
//! buffer. Tree-sitter is not used.
const std = @import("std");
const Lang = @import("../editor.zig").Lang;

/// The first 16 share their Face's number; the rest, Org's, are
/// mapped to the Face of the same name.
pub const Class = enum(u8) { text, comment, string, number, keyword, constant, def, type_, builtin, punct, paren1, paren2, paren3, heading, link, code, h2, h3, h4, todo, done, tag, date, strong, emph, under, strike, verbatim, orgcode, table, meta, hide };

pub const State = u8;
pub const st_normal: State = 0;
pub const st_string: State = 1;
pub const st_block: State = 2;
pub const st_triple: State = 3;
pub const st_triple1: State = 4;
pub const st_fence: State = 5;
/// HTML: inside a tag, where attributes run on to the next line.
pub const st_tag: State = 6;

const kw = struct {
    const zig = [_][]const u8{ "const", "var", "fn", "pub", "return", "if", "else", "while", "for", "switch", "break", "continue", "try", "catch", "defer", "errdefer", "struct", "enum", "union", "error", "orelse", "and", "or", "comptime", "inline", "test", "export", "extern", "packed", "usingnamespace", "anytype", "unreachable", "noreturn", "callconv", "threadlocal", "align", "opaque", "suspend", "resume", "nosuspend", "asm", "volatile", "linksection", "allowzero" };
    const python = [_][]const u8{ "def", "class", "return", "if", "elif", "else", "while", "for", "in", "not", "and", "or", "is", "import", "from", "as", "with", "try", "except", "finally", "raise", "pass", "break", "continue", "lambda", "yield", "global", "nonlocal", "assert", "del", "async", "await", "match", "case" };
    const go = [_][]const u8{ "func", "package", "import", "return", "if", "else", "for", "range", "switch", "case", "default", "break", "continue", "go", "defer", "select", "chan", "map", "struct", "interface", "type", "var", "const", "fallthrough", "goto" };
    const js = [_][]const u8{ "function", "const", "let", "var", "return", "if", "else", "for", "while", "do", "switch", "case", "default", "break", "continue", "new", "class", "extends", "import", "export", "from", "try", "catch", "finally", "throw", "async", "await", "typeof", "instanceof", "in", "of", "yield", "this", "super", "delete", "void", "interface", "type", "enum" };
    const sh = [_][]const u8{ "if", "then", "else", "elif", "fi", "for", "while", "until", "do", "done", "case", "esac", "in", "function", "return", "local", "export", "set", "exit", "end", "begin", "and", "or", "not", "switch" };
    const c = [_][]const u8{ "int", "char", "void", "long", "short", "unsigned", "signed", "float", "double", "struct", "union", "enum", "typedef", "static", "const", "extern", "return", "if", "else", "for", "while", "do", "switch", "case", "default", "break", "continue", "goto", "sizeof", "volatile", "inline", "#include", "#define", "#if", "#ifdef", "#ifndef", "#endif", "#else" };
    const nix = [_][]const u8{ "let", "in", "with", "rec", "inherit", "if", "then", "else", "assert", "import" };
    const quint = [_][]const u8{ "module", "import", "const", "var", "val", "def", "pure", "action", "temporal", "run", "type", "if", "else", "all", "any", "nondet", "export", "from", "as", "and", "or", "not", "iff", "implies", "match" };
    const lisp = [_][]const u8{ "def", "defn", "defn-", "defmacro", "defmulti", "defmethod", "defonce", "defprotocol", "defrecord", "deftype", "deftest", "fn", "let", "letfn", "loop", "recur", "if", "if-let", "if-not", "when", "when-let", "when-not", "when-some", "if-some", "cond", "condp", "case", "do", "doseq", "dotimes", "for", "try", "catch", "finally", "throw", "ns", "require", "import", "quote", "var", "binding", "and", "or", "not", "->", "->>", "some->", "cond->", "as->", "doto", "define", "lambda", "let*", "letrec", "begin", "set!", "defun", "defvar", "setq", "progn", "use-modules", "define-module", "define-public", "unless" };
    const rust = [_][]const u8{ "as", "async", "await", "break", "const", "continue", "crate", "dyn", "else", "enum", "extern", "fn", "for", "if", "impl", "in", "let", "loop", "match", "mod", "move", "mut", "pub", "ref", "return", "static", "struct", "super", "trait", "type", "unsafe", "use", "where", "while", "Self" };
    const constants = [_][]const u8{ "true", "false", "nil", "null", "None", "True", "False", "undefined", "NaN", "self" };
};

fn keywords(l: Lang) []const []const u8 {
    return switch (l) {
        .zig => &kw.zig,
        .python => &kw.python,
        .go => &kw.go,
        .js => &kw.js,
        .sh => &kw.sh,
        .c => &kw.c,
        .nix => &kw.nix,
        .quint => &kw.quint,
        .rust => &kw.rust,
        .clojure, .scheme, .elisp => &kw.lisp,
        else => &.{},
    };
}

fn isLispLang(l: Lang) bool {
    return l == .clojure or l == .scheme or l == .elisp;
}

fn lineComment(l: Lang) []const u8 {
    return switch (l) {
        .zig, .go, .js, .c, .quint, .rust => "//",
        .python, .sh, .nix, .toml, .yaml => "#",
        .clojure, .scheme, .elisp => ";",
        else => "",
    };
}

fn hasBlock(l: Lang) bool {
    return l == .go or l == .js or l == .c or l == .css or l == .nix or l == .quint or l == .rust;
}

fn isWord(c: u8) bool {
    return std.ascii.isAlphanumeric(c) or c == '_' or c >= 0x80;
}

fn isLispSym(c: u8) bool {
    return !(c == ' ' or c == '\t' or c == '(' or c == ')' or c == '[' or c == ']' or c == '{' or c == '}' or c == '"' or c == ';' or c == ',' or c == '\'' or c == '`' or c == '@' or c == '^');
}

fn member(w: []const u8, list: []const []const u8) bool {
    for (list) |k| if (std.mem.eql(u8, k, w)) return true;
    return false;
}

/// Colours line (without its newline) into cls, one class a byte, and
/// returns the state at the next line's start.
pub fn line(lang: Lang, s: []const u8, start_state: State, cls: []Class) State {
    @memset(cls[0..s.len], .text);
    if (lang == .markdown) return markdown(s, start_state, cls);
    if (lang == .org) return org(s, start_state, cls);
    if (lang == .text) return st_normal;
    if (lang == .html) return html(s, start_state, cls);
    defer if (lang == .json) jsonKeys(s, cls);
    var st = start_state;
    var i: usize = 0;
    const lc = lineComment(lang);
    const lisp = isLispLang(lang);
    const kws = keywords(lang);
    var depth: u8 = 0;
    var prev_word_def = false;
    while (i < s.len) {
        switch (st) {
            st_string => {
                const b = i;
                while (i < s.len and s[i] != '"') : (i += 1) {
                    if (s[i] == '\\') i += 1;
                }
                if (i < s.len) {
                    i += 1;
                    st = st_normal;
                }
                @memset(cls[b..@min(i, s.len)], .string);
                continue;
            },
            st_block => {
                const b = i;
                const e = std.mem.indexOfPos(u8, s, i, "*/");
                i = if (e) |x| x + 2 else s.len;
                if (e != null) st = st_normal;
                @memset(cls[b..i], .comment);
                continue;
            },
            st_triple, st_triple1 => {
                const q: []const u8 = if (st == st_triple) "\"\"\"" else "'''";
                const b = i;
                const e = std.mem.indexOfPos(u8, s, i, q);
                i = if (e) |x| x + 3 else s.len;
                if (e != null) st = st_normal;
                @memset(cls[b..i], .string);
                continue;
            },
            else => {},
        }
        const c = s[i];
        if (lc.len > 0 and std.mem.startsWith(u8, s[i..], lc) and !(lang == .sh and i > 0 and s[i - 1] != ' ' and s[i - 1] != '\t')) {
            @memset(cls[i..], .comment);
            return st;
        }
        if (hasBlock(lang) and std.mem.startsWith(u8, s[i..], if (lang == .nix) "/*" else "/*")) {
            st = st_block;
            continue;
        }
        if (lang == .python and (std.mem.startsWith(u8, s[i..], "\"\"\"") or std.mem.startsWith(u8, s[i..], "'''"))) {
            st = if (s[i] == '"') st_triple else st_triple1;
            @memset(cls[i .. i + 3], .string);
            i += 3;
            continue;
        }
        if (c == '"') {
            cls[i] = .string;
            i += 1;
            st = st_string;
            continue;
        }
        if (lang == .rust and c == '\'' and !(i + 2 < s.len and (s[i + 1] == '\\' or s[i + 2] == '\''))) {
            // A lifetime ('a), not a character.
            const b = i;
            i += 1;
            while (i < s.len and isWord(s[i])) i += 1;
            @memset(cls[b..i], .constant);
            continue;
        }
        if (lang == .rust and c == '#' and i + 1 < s.len and (s[i + 1] == '[' or s[i + 1] == '!')) {
            // An attribute, #[derive(Debug)], to its closing bracket.
            const e = std.mem.indexOfScalarPos(u8, s, i, ']') orelse s.len - 1;
            @memset(cls[i .. e + 1], .builtin);
            i = e + 1;
            continue;
        }
        if (lang == .css and c == '#' and i + 1 < s.len and std.ascii.isHex(s[i + 1])) {
            const b = i;
            i += 1;
            while (i < s.len and std.ascii.isAlphanumeric(s[i])) i += 1;
            @memset(cls[b..i], .number);
            continue;
        }
        if (c == '\'' and !lisp and lang != .zig and lang != .nix and lang != .toml) {
            // A character or single-quoted string, on this line only.
            const b = i;
            i += 1;
            while (i < s.len and s[i] != '\'') : (i += 1) {
                if (s[i] == '\\') i += 1;
            }
            i = @min(i + 1, s.len);
            @memset(cls[b..i], .string);
            continue;
        }
        if (lang == .zig and c == '\'') {
            const b = i;
            i += 1;
            while (i < s.len and s[i] != '\'') : (i += 1) {
                if (s[i] == '\\') i += 1;
            }
            i = @min(i + 1, s.len);
            @memset(cls[b..i], .string);
            continue;
        }
        if (lisp) {
            if (c == '\\' and i + 1 < s.len) {
                const b = i;
                i += 2;
                while (i < s.len and std.ascii.isAlphanumeric(s[i])) i += 1;
                @memset(cls[b..i], .string);
                continue;
            }
            if (c == '(' or c == '[' or c == '{') {
                cls[i] = parenClass(depth);
                depth +%= 1;
                i += 1;
                continue;
            }
            if (c == ')' or c == ']' or c == '}') {
                depth -%= 1;
                cls[i] = parenClass(depth);
                i += 1;
                continue;
            }
            if (c == ':') {
                const b = i;
                while (i < s.len and isLispSym(s[i])) i += 1;
                @memset(cls[b..i], .constant);
                continue;
            }
            if (isLispSym(c) and c != '#') {
                const b = i;
                while (i < s.len and isLispSym(s[i])) i += 1;
                const w = s[b..i];
                const after_open = b > 0 and (s[b - 1] == '(');
                if (std.ascii.isDigit(w[0]) or (w.len > 1 and (w[0] == '-' or w[0] == '+') and std.ascii.isDigit(w[1]))) {
                    @memset(cls[b..i], .number);
                } else if (member(w, &kw.constants)) {
                    @memset(cls[b..i], .constant);
                } else if (prev_word_def) {
                    @memset(cls[b..i], .def);
                } else if (after_open and member(w, kws)) {
                    @memset(cls[b..i], .keyword);
                } else if (after_open) {
                    @memset(cls[b..i], .builtin);
                }
                prev_word_def = after_open and std.mem.startsWith(u8, w, "def");
                continue;
            }
            i += 1;
            continue;
        }
        if (std.ascii.isDigit(c)) {
            const b = i;
            while (i < s.len and (std.ascii.isAlphanumeric(s[i]) or s[i] == '.' or s[i] == '_')) i += 1;
            @memset(cls[b..i], .number);
            continue;
        }
        if (isWord(c) or c == '@' or (c == '#' and lang == .c)) {
            const b = i;
            i += 1;
            while (i < s.len and (isWord(s[i]) or (lang == .css and s[i] == '-'))) i += 1;
            const w = s[b..i];
            if (prev_word_def) {
                @memset(cls[b..i], .def);
                prev_word_def = false;
            } else if (member(w, kws)) {
                @memset(cls[b..i], .keyword);
                prev_word_def = std.mem.eql(u8, w, "fn") or std.mem.eql(u8, w, "def") or std.mem.eql(u8, w, "func") or std.mem.eql(u8, w, "function") or std.mem.eql(u8, w, "class");
            } else if (member(w, &kw.constants)) {
                @memset(cls[b..i], .constant);
            } else if (w[0] == '@') {
                @memset(cls[b..i], .builtin);
            } else if (lang == .rust and i < s.len and s[i] == '!') {
                @memset(cls[b .. i + 1], .builtin);
                i += 1;
            } else if (lang == .css and cssProperty(s, b, i)) {
                @memset(cls[b..i], .builtin);
            } else if (std.ascii.isUpper(w[0])) {
                @memset(cls[b..i], .type_);
            } else if (i < s.len and s[i] == '(') {
                @memset(cls[b..i], .builtin);
            }
            continue;
        }
        if (std.mem.indexOfScalar(u8, "{}[]()", c) != null) cls[i] = .punct;
        i += 1;
    }
    // A string runs on in Lisps, shell, Nix and Go raw; elsewhere it ends.
    if (st == st_string and !(lisp or lang == .sh or lang == .nix or lang == .toml or lang == .python or lang == .rust)) st = st_normal;
    return st;
}

/// A CSS property: the first word of a declaration, before its colon.
fn cssProperty(s: []const u8, b: usize, e: usize) bool {
    var k = b;
    while (k > 0 and (s[k - 1] == ' ' or s[k - 1] == '\t')) k -= 1;
    if (!(k == 0 or s[k - 1] == '{' or s[k - 1] == ';')) return false;
    var j = e;
    while (j < s.len and s[j] == ' ') j += 1;
    return j < s.len and s[j] == ':';
}

/// JSON: a string before a colon is a key.
fn jsonKeys(s: []const u8, cls: []Class) void {
    var i: usize = 0;
    while (i < s.len) : (i += 1) {
        if (s[i] != ':' or cls[i] == .string) continue;
        var e = i;
        while (e > 0 and (s[e - 1] == ' ' or s[e - 1] == '\t')) e -= 1;
        if (e == 0 or s[e - 1] != '"' or cls[e - 1] != .string) continue;
        var b = e - 1;
        while (b > 0 and cls[b - 1] == .string) b -= 1;
        @memset(cls[b..e], .keyword);
    }
}

/// HTML: tag names, attribute names and values, entities and comments.
/// A comment (st_block) or a tag (st_tag) runs on to later lines.
fn html(s: []const u8, start_state: State, cls: []Class) State {
    var st = start_state;
    var i: usize = 0;
    while (i < s.len) {
        if (st == st_block) {
            const b = i;
            const e = std.mem.indexOfPos(u8, s, i, "-->");
            i = if (e) |x| x + 3 else s.len;
            if (e != null) st = st_normal;
            @memset(cls[b..i], .comment);
            continue;
        }
        const c = s[i];
        if (st == st_tag) {
            if (c == '>' or (c == '/' and i + 1 < s.len and s[i + 1] == '>')) {
                const e = if (c == '/') i + 2 else i + 1;
                @memset(cls[i..e], .punct);
                i = e;
                st = st_normal;
            } else if (c == '"' or c == '\'') {
                const e = std.mem.indexOfScalarPos(u8, s, i + 1, c) orelse s.len - 1;
                @memset(cls[i .. e + 1], .string);
                i = e + 1;
            } else if (isWord(c)) {
                const b = i;
                while (i < s.len and (isWord(s[i]) or s[i] == '-' or s[i] == ':')) i += 1;
                @memset(cls[b..i], .type_);
            } else i += 1;
            continue;
        }
        if (std.mem.startsWith(u8, s[i..], "<!--")) {
            st = st_block;
            continue;
        }
        if (c == '<' and i + 1 < s.len and (isWord(s[i + 1]) or s[i + 1] == '/' or s[i + 1] == '!')) {
            const b = i;
            i += 1;
            if (s[i] == '/' or s[i] == '!') i += 1;
            cls[b] = .punct;
            const n = i;
            while (i < s.len and (isWord(s[i]) or s[i] == '-')) i += 1;
            @memset(cls[n..i], .keyword);
            st = st_tag;
            continue;
        }
        if (c == '&') {
            if (std.mem.indexOfScalarPos(u8, s, i, ';')) |e| if (e - i < 10) {
                @memset(cls[i .. e + 1], .constant);
                i = e + 1;
                continue;
            };
        }
        i += 1;
    }
    return st;
}

fn parenClass(depth: u8) Class {
    return switch (depth % 3) {
        0 => .paren1,
        1 => .paren2,
        else => .paren3,
    };
}

fn markdown(s: []const u8, start_state: State, cls: []Class) State {
    if (std.mem.startsWith(u8, std.mem.trimStart(u8, s, " "), "```")) {
        @memset(cls[0..s.len], .code);
        return if (start_state == st_fence) st_normal else st_fence;
    }
    if (start_state == st_fence) {
        @memset(cls[0..s.len], .code);
        return st_fence;
    }
    if (s.len > 0 and s[0] == '#') {
        @memset(cls[0..s.len], .heading);
        return st_normal;
    }
    var i: usize = 0;
    while (i < s.len) : (i += 1) {
        if (s[i] == '`') {
            const e = std.mem.indexOfScalarPos(u8, s, i + 1, '`') orelse break;
            @memset(cls[i .. e + 1], .code);
            i = e;
        } else if (s[i] == '[') {
            const e = std.mem.indexOfScalarPos(u8, s, i + 1, ']') orelse break;
            @memset(cls[i .. e + 1], .link);
            i = e;
        } else if ((s[i] == '*' or s[i] == '-') and i == 0) {
            cls[i] = .keyword;
        }
    }
    return st_normal;
}

/// Org: org.zig parses each line and colours it; inside a src block the
/// block's language colours it.
fn org(s: []const u8, start_state: State, cls: []Class) State {
    return @import("org.zig").colour(s, start_state, cls);
}

test "org" {
    var cls: [80]Class = undefined;
    _ = line(.org, "* T12 Title", st_normal, &cls);
    try std.testing.expectEqual(Class.heading, cls[3]);
    _ = line(.org, "** a1 ask", st_normal, &cls);
    try std.testing.expectEqual(Class.hide, cls[0]);
    try std.testing.expectEqual(Class.h2, cls[3]);
    _ = line(.org, "*** DONE x :t:", st_normal, &cls);
    try std.testing.expectEqual(Class.done, cls[4]);
    try std.testing.expectEqual(Class.tag, cls[12]);
    _ = line(.org, "a *b* /c/ =d= [[e][f]] <2026-12-01 Tue>", st_normal, &cls);
    try std.testing.expectEqual(Class.strong, cls[3]);
    try std.testing.expectEqual(Class.emph, cls[7]);
    try std.testing.expectEqual(Class.verbatim, cls[11]);
    try std.testing.expectEqual(Class.link, cls[15]);
    try std.testing.expectEqual(Class.date, cls[25]);
    const p = "see /home/x/a.html line 3 and https://e.com/q [tern] done";
    _ = line(.org, p, st_normal, &cls);
    try std.testing.expectEqual(Class.text, cls[0]);
    try std.testing.expectEqual(Class.link, cls[4]);
    try std.testing.expectEqual(Class.link, cls[17]);
    try std.testing.expectEqual(Class.text, cls[18]);
    try std.testing.expectEqual(Class.link, cls[34]);
    try std.testing.expectEqual(Class.constant, cls[46]);
    // A src block is coloured by its language: defn is a Clojure keyword.
    const in = line(.org, "#+begin_src clojure", st_normal, &cls);
    try std.testing.expect(in != st_normal);
    try std.testing.expectEqual(in, line(.org, "(defn f [])", in, &cls));
    try std.testing.expectEqual(Class.keyword, cls[1]);
    try std.testing.expectEqual(st_normal, line(.org, "#+end_src", in, &cls));
    const res = line(.org, "#+begin_result done 1", st_normal, &cls);
    _ = line(.org, "=> 1", res, &cls);
    try std.testing.expectEqual(Class.code, cls[0]);
    // varv transcripts frame a call and its result instead: a frame line is
    // meta, a call's lines are Clojure, a result's are code, and only the
    // closing frame line ends one.
    const fr = line(.org, "╭─ clojure", st_normal, &cls);
    try std.testing.expect(fr != st_normal);
    try std.testing.expectEqual(Class.meta, cls[0]);
    try std.testing.expectEqual(fr, line(.org, "  (defn f [])", fr, &cls));
    try std.testing.expectEqual(Class.keyword, cls[3]);
    try std.testing.expectEqual(st_normal, line(.org, "╰─", fr, &cls));
    const rr = line(.org, "╭─ result", st_normal, &cls);
    try std.testing.expectEqual(rr, line(.org, "  #+end_src", rr, &cls));
    try std.testing.expectEqual(rr, line(.org, "  * not a heading", rr, &cls));
    try std.testing.expectEqual(Class.code, cls[2]);
    try std.testing.expectEqual(st_normal, line(.org, "╰─", rr, &cls));
    // In an org block of a file, a frame line is just text.
    try std.testing.expectEqual(in, line(.org, "╰─", in, &cls));
}

test "lexers" {
    var cls: [64]Class = undefined;
    const s = "(defn foo [x] :k \"s\") ; c";
    _ = line(.clojure, s, st_normal, &cls);
    try std.testing.expectEqual(Class.keyword, cls[1]);
    try std.testing.expectEqual(Class.def, cls[6]);
    try std.testing.expectEqual(Class.constant, cls[14]);
    try std.testing.expectEqual(Class.string, cls[17]);
    try std.testing.expectEqual(Class.comment, cls[22]);
    const z = "const x = 42; // hi";
    _ = line(.zig, z, st_normal, &cls);
    try std.testing.expectEqual(Class.keyword, cls[0]);
    try std.testing.expectEqual(Class.number, cls[10]);
    try std.testing.expectEqual(Class.comment, cls[15]);
    try std.testing.expectEqual(st_string, line(.clojure, "(def s \"abc", st_normal, &cls));
    try std.testing.expectEqual(st_block, line(.c, "x /* y", st_normal, &cls));
    // Rust: a lifetime is not a character; macros and attributes.
    const r = "fn f<'a>(x: &'a str) -> char { println!(\"{}\", 'c'); }";
    _ = line(.rust, r, st_normal, &cls);
    try std.testing.expectEqual(Class.keyword, cls[0]);
    try std.testing.expectEqual(Class.def, cls[3]);
    try std.testing.expectEqual(Class.constant, cls[5]);
    try std.testing.expectEqual(Class.text, cls[18]);
    try std.testing.expectEqual(Class.builtin, cls[33]);
    try std.testing.expectEqual(Class.string, cls[48]);
    _ = line(.rust, "#[derive(Debug)] struct S;", st_normal, &cls);
    try std.testing.expectEqual(Class.builtin, cls[8]);
    try std.testing.expectEqual(Class.keyword, cls[17]);
    // HTML: a tag's attributes run on to the next line; comments too.
    const h = line(.html, "<a href=\"x\" &amp; <!-- c", st_normal, &cls);
    try std.testing.expectEqual(Class.keyword, cls[1]);
    try std.testing.expectEqual(Class.type_, cls[3]);
    try std.testing.expectEqual(Class.string, cls[8]);
    try std.testing.expectEqual(st_tag, h);
    try std.testing.expectEqual(st_normal, line(.html, "class=b>x &amp; y", h, &cls));
    try std.testing.expectEqual(Class.type_, cls[0]);
    try std.testing.expectEqual(Class.constant, cls[11]);
    try std.testing.expectEqual(st_block, line(.html, "<p>x</p> <!-- c", st_normal, &cls));
    try std.testing.expectEqual(st_normal, line(.html, "c --> <br/>", st_block, &cls));
    try std.testing.expectEqual(Class.comment, cls[0]);
    try std.testing.expectEqual(Class.keyword, cls[7]);
    // CSS: properties, hex colours, comments.
    _ = line(.css, "a { background-color: #fff; } /* c */", st_normal, &cls);
    try std.testing.expectEqual(Class.builtin, cls[4]);
    try std.testing.expectEqual(Class.builtin, cls[15]);
    try std.testing.expectEqual(Class.number, cls[22]);
    try std.testing.expectEqual(Class.comment, cls[32]);
    // JSON: keys apart from values.
    _ = line(.json, "{\"k\": \"v\", \"n\" : 1}", st_normal, &cls);
    try std.testing.expectEqual(Class.keyword, cls[2]);
    try std.testing.expectEqual(Class.string, cls[7]);
    try std.testing.expectEqual(Class.keyword, cls[12]);
    try std.testing.expectEqual(Class.number, cls[17]);
}
