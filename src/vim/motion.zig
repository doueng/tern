//! Vim's motions and text objects over a buffer, ported from Vim's
//! search.c and textobject.c (fwd_word, bck_word, end_word, bckend_word,
//! findpar, current_word, current_block, current_quote). Each returns a
//! position or a range and never edits.
const std = @import("std");
const text = @import("../core/text.zig");
const Buffer = @import("../core/buffer.zig").Buffer;

pub const Kind = enum { exclusive, inclusive, linewise };

fn skipChars(b: *const Buffer, pos: *u64, cls: u2, big: bool, fwd: bool) bool {
    var guard: u64 = 0;
    while (text.class(b, pos.*, big) == cls) : (guard += 1) {
        const r = if (fwd) text.inc(b, pos) else text.dec(b, pos);
        if (r == -1) return true;
        if (guard > b.len() + 2) return true;
    }
    return false;
}

fn lineEmptyAt(b: *const Buffer, pos: u64) bool {
    const l = text.lineOf(b, pos);
    return text.start(b, l) == pos and text.empty(b, l);
}

/// w and W. eol: an operator is pending, so the last word stops at its
/// line's end. False when it could not move at all.
pub fn fwdWord(b: *const Buffer, pos: *u64, count_: u64, big: bool, eol: bool) bool {
    var count = count_;
    while (count > 0) {
        count -= 1;
        const sclass = text.class(b, pos.*, big);
        var i = text.inc(b, pos);
        if (i == -1) return false;
        if (i >= 1 and eol and count == 0) return true;
        if (sclass != 0) {
            while (text.class(b, pos.*, big) == sclass) {
                i = text.inc(b, pos);
                if (i == -1 or (i >= 1 and eol and count == 0)) return true;
            }
        }
        while (text.class(b, pos.*, big) == 0) {
            if (lineEmptyAt(b, pos.*)) break;
            i = text.inc(b, pos);
            if (i == -1 or (i >= 1 and eol and count == 0)) return true;
        }
    }
    return true;
}

/// b and B.
pub fn bckWord(b: *const Buffer, pos: *u64, count_: u64, big: bool, stop_: bool) bool {
    var count = count_;
    var stop = stop_;
    while (count > 0) {
        count -= 1;
        const sclass = text.class(b, pos.*, big);
        if (text.dec(b, pos) == -1) return false;
        var finished = false;
        if (!stop or sclass == text.class(b, pos.*, big) or sclass == 0) {
            while (text.class(b, pos.*, big) == 0) {
                if (lineEmptyAt(b, pos.*)) {
                    finished = true;
                    break;
                }
                if (text.dec(b, pos) == -1) return true;
            }
            if (!finished and skipChars(b, pos, text.class(b, pos.*, big), big, false)) return true;
        }
        if (!finished) _ = text.inc(b, pos);
        stop = false;
    }
    return true;
}

/// e and E.
pub fn endWord(b: *const Buffer, pos: *u64, count_: u64, big: bool, stop_: bool, empty: bool) bool {
    var count = count_;
    var stop = stop_;
    while (count > 0) {
        count -= 1;
        const sclass = text.class(b, pos.*, big);
        if (text.inc(b, pos) == -1) return false;
        var finished = false;
        if (text.class(b, pos.*, big) == sclass and sclass != 0) {
            if (skipChars(b, pos, sclass, big, true)) return false;
        } else if (!stop or sclass == 0) {
            while (text.class(b, pos.*, big) == 0) {
                if (lineEmptyAt(b, pos.*) and empty) {
                    finished = true;
                    break;
                }
                if (text.inc(b, pos) == -1) return false;
            }
            if (!finished and skipChars(b, pos, text.class(b, pos.*, big), big, true)) return false;
        }
        if (!finished) _ = text.dec(b, pos);
        stop = false;
    }
    return true;
}

/// ge and gE.
pub fn bckendWord(b: *const Buffer, pos: *u64, count_: u64, big: bool, eol: bool) bool {
    var count = count_;
    while (count > 0) {
        count -= 1;
        const sclass = text.class(b, pos.*, big);
        var i = text.dec(b, pos);
        if (i == -1) return false;
        if (eol and i == 1) return true;
        if (sclass != 0) {
            while (text.class(b, pos.*, big) == sclass) {
                i = text.dec(b, pos);
                if (i == -1 or (eol and i == 1)) return true;
            }
        }
        while (text.class(b, pos.*, big) == 0) {
            if (lineEmptyAt(b, pos.*)) break;
            i = text.dec(b, pos);
            if (i == -1 or (eol and i == 1)) return true;
        }
    }
    return true;
}

/// { and }: to the count'th empty line (or the text's start or end).
/// Sets inclusive when it ended on the last character of the text.
pub fn findPar(b: *const Buffer, pos: *u64, fwd: bool, count_: u64, inclusive: *bool) bool {
    var line = text.lineOf(b, pos.*);
    const last = text.lastLine(b);
    var count = count_;
    while (count > 0) : (count -= 1) {
        var did_skip = false;
        var first = true;
        while (true) {
            if (!text.empty(b, line)) did_skip = true;
            if (!first and did_skip and text.empty(b, line)) break;
            if (fwd) {
                if (line >= last) {
                    if (count > 1) return false;
                    // To the end of the last line.
                    pos.* = text.nul(b, last);
                    if (pos.* > text.start(b, last)) {
                        pos.* = text.lastChar(b, last);
                        inclusive.* = true;
                    }
                    return true;
                }
                line += 1;
            } else {
                if (line == 0) {
                    if (count > 1) return false;
                    pos.* = 0;
                    return true;
                }
                line -= 1;
            }
            first = false;
        }
    }
    pos.* = text.start(b, line);
    return true;
}

/// f, F, t and T within the line: the count'th c. For t, skip a match
/// right next to the cursor when repeating (Vim's cpo without ';').
pub fn findChar(b: *const Buffer, pos: u64, c: u21, fwd: bool, till: bool, count: u64, repeat: bool) ?u64 {
    const line = text.lineOf(b, pos);
    const s = text.start(b, line);
    const n = text.nul(b, line);
    var p = pos;
    var left = count;
    var first = true;
    while (left > 0) {
        if (fwd) {
            p = text.nextChar(b, p);
            if (p >= n) return null;
        } else {
            if (p <= s) return null;
            p = text.prevChar(b, p);
        }
        if (text.charAt(b, p).cp == c) {
            if (till and repeat and first and left == 1) {
                const adj = if (fwd) text.nextChar(b, pos) == p else text.prevChar(b, pos) == p;
                if (adj) {
                    first = false;
                    continue;
                }
            }
            left -= 1;
        }
        first = false;
    }
    if (till) return if (fwd) text.prevChar(b, p) else text.nextChar(b, p);
    return p;
}

const pairs = "(){}[]";

fn isOpen(c: u8) bool {
    return c == '(' or c == '{' or c == '[';
}
fn closer(c: u8) u8 {
    return switch (c) {
        '(' => ')',
        '{' => '}',
        '[' => ']',
        ')' => '(',
        '}' => '{',
        ']' => '[',
        else => 0,
    };
}

/// %: the bracket under or after the cursor on its line, and its match.
/// Quotes and comments are not considered, as Vim's default.
pub fn matchPair(b: *const Buffer, pos: u64) ?u64 {
    const line = text.lineOf(b, pos);
    const n = text.nul(b, line);
    var p = pos;
    while (p < n and std.mem.indexOfScalar(u8, pairs, b.byteAt(p)) == null) p += 1;
    if (p >= n) return null;
    const c = b.byteAt(p);
    const want = closer(c);
    var depth: u64 = 0;
    if (isOpen(c)) {
        var q = p;
        while (q < b.len()) : (q += 1) {
            const x = b.byteAt(q);
            if (x == c) depth += 1;
            if (x == want) {
                depth -= 1;
                if (depth == 0) return q;
            }
        }
    } else {
        var q = p + 1;
        while (q > 0) {
            q -= 1;
            const x = b.byteAt(q);
            if (x == c) depth += 1;
            if (x == want) {
                depth -= 1;
                if (depth == 0) return q;
            }
        }
    }
    return null;
}

pub const Obj = struct { from: u64, to: u64, linewise: bool = false };

/// iw, aw, iW, aW (count words, Vim's current_word without Visual).
pub fn word(b: *const Buffer, pos: u64, count_: u64, around: bool, big: bool) ?Obj {
    var start = pos;
    var include = around;
    var count = count_;
    const line = text.lineOf(b, pos);
    const ls = text.start(b, line);
    // Back to the start of the word or white run the cursor is in.
    const cls0 = text.class(b, start, big);
    while (start > ls) {
        const pp = text.prevChar(b, start);
        if (text.class(b, pp, big) != cls0) break;
        start = pp;
    }
    var end = start;
    const n = text.nul(b, line);
    if (cls0 == 0 and include) {
        // aw on white space: the white space and the word after it.
        end = skipClass(b, end, n, 0, big);
        include = false;
        end = skipClass(b, end, n, text.class(b, end, big), big);
    } else {
        end = skipClass(b, end, n, cls0, big);
    }
    count -= 1;
    var include_white = include;
    while (count > 0) : (count -= 1) {
        if (end >= n) break;
        const c = text.class(b, end, big);
        end = skipClass(b, end, n, c, big);
        if (include_white or c == 0) {
            if (end < n) end = skipClass(b, end, n, text.class(b, end, big), big);
        }
        include_white = false;
    }
    if (include) {
        // Trailing white space; else leading when there is none.
        const after = skipClass(b, end, n, 0, big);
        if (after > end and text.class(b, end, big) == 0) {
            end = after;
        } else {
            // As Vim's current_word: not the white space that is the
            // line's indent.
            var s = start;
            while (s > ls) {
                const pp = text.prevChar(b, s);
                if (text.class(b, pp, big) != 0) break;
                s = pp;
            }
            if (s > ls) start = s;
        }
    }
    if (end == start) return null;
    return .{ .from = start, .to = end };
}

fn skipClass(b: *const Buffer, from: u64, n: u64, cls: u2, big: bool) u64 {
    var p = from;
    while (p < n and text.class(b, p, big) == cls) p = text.nextChar(b, p);
    return p;
}

/// i( a( i{ a{ i[ a[ i< a<: the count'th enclosing pair. Inner of a pair
/// spanning lines excludes the newline after the opener and the indent
/// before the closer, as Vim does.
pub fn block(b: *const Buffer, pos: u64, open: u8, close: u8, count: u64, around: bool) ?Obj {
    var depth: u64 = 0;
    var p = pos;
    var found: u64 = 0;
    var o: u64 = undefined;
    // On the opener or closer itself counts as inside.
    if (b.byteAt(p) == close) {
        p = p;
    } else if (b.byteAt(p) == open) {
        p = p + 1;
    }
    while (found < count) {
        if (p == 0) {
            // Not inside one: the next pair after the cursor, as Neovim.
            if (found > 0) return null;
            var f = pos;
            const len0 = b.len();
            while (f < len0 and b.byteAt(f) != open) f += 1;
            if (f >= len0) return null;
            o = f;
            found = count;
            break;
        }
        p -= 1;
        const c = b.byteAt(p);
        if (c == close) depth += 1;
        if (c == open) {
            if (depth == 0) {
                found += 1;
                o = p;
                continue;
            }
            depth -= 1;
        }
    }
    var q = o + 1;
    depth = 0;
    const len = b.len();
    while (q < len) : (q += 1) {
        const c = b.byteAt(q);
        if (c == open) depth += 1;
        if (c == close) {
            if (depth == 0) break;
            depth -= 1;
        }
    }
    if (q >= len) return null;
    if (around) return .{ .from = o, .to = q + 1 };
    var from = o + 1;
    var to = q;
    if (b.byteAt(from) == '\n') {
        from += 1;
        // Closer alone on its line: stop before that line's indent.
        const cl = text.lineOf(b, q);
        if (text.firstNonBlank(b, cl) == q and text.lineOf(b, from) <= cl) {
            to = text.start(b, cl);
            if (to > from) {
                return .{ .from = from, .to = to, .linewise = true };
            }
        }
    }
    return .{ .from = from, .to = to };
}

/// i" a" i' a' i` a` within the line, as Vim's current_quote: quotes
/// are paired from the line's start.
pub fn quote(b: *const Buffer, pos: u64, q: u8, around: bool) ?Obj {
    const line = text.lineOf(b, pos);
    const s = text.start(b, line);
    const n = text.nul(b, line);
    var open: ?u64 = null;
    var p = s;
    var qs: [256]u64 = undefined;
    var nq: usize = 0;
    while (p < n and nq < qs.len) : (p += 1) {
        const c = b.byteAt(p);
        if (c == '\\') {
            p += 1;
            continue;
        }
        if (c == q) {
            qs[nq] = p;
            nq += 1;
        }
    }
    var i: usize = 0;
    var close: u64 = undefined;
    while (i + 1 < nq) : (i += 2) {
        if (pos >= qs[i] and pos <= qs[i + 1]) {
            open = qs[i];
            close = qs[i + 1];
            break;
        }
    }
    if (open == null) {
        // Not inside: the first pair after the cursor.
        i = 0;
        while (i + 1 < nq) : (i += 2) {
            if (qs[i] > pos) {
                open = qs[i];
                close = qs[i + 1];
                break;
            }
        }
    }
    const o = open orelse return null;
    if (!around) return .{ .from = o + 1, .to = close };
    var to = close + 1;
    var from = o;
    if (to < n and text.isBlank(b.byteAt(to))) {
        while (to < n and text.isBlank(b.byteAt(to))) to += 1;
    } else {
        while (from > s and text.isBlank(b.byteAt(from - 1))) from -= 1;
    }
    return .{ .from = from, .to = to };
}

/// ip and ap: count paragraphs (runs of non-empty or of empty lines),
/// linewise.
pub fn paragraph(b: *const Buffer, pos: u64, count: u64, around: bool) ?Obj {
    var l1 = text.lineOf(b, pos);
    const last = text.lastLine(b);
    const white = text.empty(b, l1);
    while (l1 > 0 and text.empty(b, l1 - 1) == white) l1 -= 1;
    var l2 = l1;
    var k: u64 = 0;
    var kind = white;
    while (k < count) : (k += 1) {
        if (k > 0) {
            if (l2 >= last) return null;
            l2 += 1;
            kind = text.empty(b, l2);
        }
        while (l2 < last and text.empty(b, l2 + 1) == kind) l2 += 1;
        if (around and !kind) {
            if (l2 < last and text.empty(b, l2 + 1)) {
                l2 += 1;
                while (l2 < last and text.empty(b, l2 + 1)) l2 += 1;
            } else if (k == 0) {
                while (l1 > 0 and text.empty(b, l1 - 1)) l1 -= 1;
            }
        } else if (around and kind) {
            if (l2 < last) {
                l2 += 1;
                while (l2 < last and !text.empty(b, l2 + 1)) l2 += 1;
            }
        }
    }
    return .{ .from = l1, .to = l2, .linewise = true };
}

/// ( and ): sentence starts, simplified: a sentence ends at . ! or ?
/// followed by white space or a line end, and an empty line is a
/// sentence too.
pub fn sentence(b: *const Buffer, pos: u64, fwd: bool, count: u64) u64 {
    var p = pos;
    var k: u64 = 0;
    const len = b.len();
    while (k < count) : (k += 1) {
        if (fwd) {
            while (p < len) {
                const c = b.byteAt(p);
                p += 1;
                if ((c == '.' or c == '!' or c == '?') and (p >= len or b.byteAt(p) == ' ' or b.byteAt(p) == '\n')) break;
                if (c == '\n' and p < len and b.byteAt(p) == '\n') break;
            }
            while (p < len and (b.byteAt(p) == ' ' or b.byteAt(p) == '\n' or b.byteAt(p) == '\t')) p += 1;
        } else {
            if (p > 0) p -= 1;
            while (p > 0 and (b.byteAt(p) == ' ' or b.byteAt(p) == '\n')) p -= 1;
            while (p > 0) {
                const c = b.byteAt(p - 1);
                if ((c == '.' or c == '!' or c == '?') and (b.byteAt(p) == ' ' or b.byteAt(p) == '\n')) break;
                if (c == '\n' and p >= 2 and b.byteAt(p - 2) == '\n') break;
                p -= 1;
            }
            while (p < len and (b.byteAt(p) == ' ' or b.byteAt(p) == '\n')) p += 1;
        }
    }
    return @min(p, if (len > 0) len - 1 else 0);
}
