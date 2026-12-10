"""Scrolling frames (T407): Tern in a pty, read by a small terminal model
that may show the screen at any byte, as Ghostty and Rex do, except while
a frame is inside synchronized output (DEC mode 2026). k and j walk a
plain file and an Org transcript up and down, in one window and in two
stacked windows, and for every key:

  - every screen a terminal could show is the frame before or the frame
    after: never half drawn or half shifted;
  - the frame after equals a full redraw (F12 here invalidates and
    redraws), so scroll regions and damage tracking leave nothing stale;
  - a key that scrolls the view by one line writes at most BUDGET bytes,
    not the whole window again.

Run: python3 -I test/scroll_frames.py rel/tern [--real 'worker T402']
(--real opens a varv view through TERN_VARV instead, with your own state).
Exits 1 on a failure."""
import os, pty, select, sys, time, fcntl, termios, struct, tempfile, shutil, re, unicodedata

COLS, ROWS = 100, 30
# Bytes for one key that scrolls a full-width window one line: the
# terminal scrolls it (DECSTBM, SD/SU), and Tern writes the new line, the
# cursor line's old and new rows and the status line, with their colours
# (about 530 for the plain file, 920 for the transcript at 100 columns,
# where the whole window was 2,300 to 3,800). Side by side windows cannot
# be scrolled alone, so each rewrites its half.
BUDGET = 1200
BUDGET_SIDE = 2500

def width(ch):
    o = ord(ch)
    if unicodedata.combining(ch) or 0xfe00 <= o <= 0xfe0f: return 0
    return 2 if unicodedata.east_asian_width(ch) in 'WF' else 1

class Term:
    """Cells of (char, fg, bg); CUP, SGR, EL, ED, DECSTBM, SU, SD, IL, DL,
    IND, RI, and mode 2026. Erases fill with the current background, as
    Ghostty's do."""
    def __init__(self, cols, rows):
        self.cols, self.rows = cols, rows
        self.fg = self.bg = None
        self.blank = lambda: (' ', None, self.bg)
        self.cells = [[(' ', None, None)] * cols for _ in range(rows)]
        self.y = self.x = 0
        self.top, self.bot = 0, rows - 1
        self.sync = False

    def snap(self):
        return tuple(tuple(r) for r in self.cells)

    def text(self, snap=None):
        s = snap or self.snap()
        return ['%2d|%s|' % (y, ''.join(c[0] for c in r)) for y, r in enumerate(s)]

    def scroll_up(self, n, top=None, bot=None):
        top = self.top if top is None else top
        bot = self.bot if bot is None else bot
        for _ in range(n):
            del self.cells[top]
            self.cells.insert(bot, [self.blank()] * self.cols)

    def scroll_down(self, n, top=None, bot=None):
        top = self.top if top is None else top
        bot = self.bot if bot is None else bot
        for _ in range(n):
            del self.cells[bot]
            self.cells.insert(top, [self.blank()] * self.cols)

    def tokens(self, data):
        """Splits bytes into escape sequences and characters."""
        i, s = 0, data
        while i < len(s):
            c = s[i]
            if c == 0x1b:
                k = s[i + 1] if i + 1 < len(s) else None
                if k == ord('['):
                    m = re.compile(rb'\[([0-9;:?<=>]*)([ -/]*)([@-~])').match(s, i + 1)
                    yield s[i:m.end()]; i = m.end(); continue
                if k in (ord(']'), ord('_'), ord('P')):
                    ends = [e for e in (s.find(b'\x1b\\', i) + 2, s.find(b'\x07', i) + 1) if e > 0]
                    e = min(ends); yield s[i:e]; i = e; continue
                yield s[i:i + 2]; i += 2; continue
            n = 1 if c < 0x80 else 2 if c < 0xe0 else 3 if c < 0xf0 else 4
            yield s[i:i + n]; i += n

    def apply(self, t):
        if t[0] == 0x1b:
            if t[1:2] == b'[': return self.csi(t[2:-1].decode(), chr(t[-1]))
            if t == b'\x1bM':
                if self.y == self.top: self.scroll_down(1)
                else: self.y = max(0, self.y - 1)
            elif t == b'\x1bD':
                if self.y == self.bot: self.scroll_up(1)
                else: self.y = min(self.rows - 1, self.y + 1)
            return
        c = t[0]
        if c < 0x20:
            if c == 13: self.x = 0
            elif c == 10:
                if self.y == self.bot: self.scroll_up(1)
                else: self.y = min(self.rows - 1, self.y + 1)
            elif c == 8: self.x = max(0, self.x - 1)
            return
        ch = t.decode('utf-8', 'replace')
        w = width(ch)
        if w == 0: return
        if self.y < self.rows and self.x < self.cols:
            row = list(self.cells[self.y])
            row[self.x] = (ch, self.fg, self.bg)
            if w == 2 and self.x + 1 < self.cols: row[self.x + 1] = ('', self.fg, self.bg)
            self.cells[self.y] = row
        self.x += w

    def csi(self, p, f):
        priv = p[:1] in ('?', '<', '=', '>')
        args = [int(a) if a.isdigit() else 0 for a in re.split('[;:]', p[1:] if priv else p)] if p else []
        a0 = args[0] if args else 0
        if priv:
            if 2026 in args and f in 'hl': self.sync = (f == 'h')
            return
        if f in 'Hf':
            self.y = min(max(a0, 1), self.rows) - 1
            self.x = min(max(args[1] if len(args) > 1 else 1, 1), self.cols) - 1
        elif f == 'm': self.sgr(args or [0])
        elif f == 'K':
            row = list(self.cells[self.y])
            rng = range(self.x, self.cols) if a0 == 0 else range(0, self.x + 1) if a0 == 1 else range(self.cols)
            for x in rng: row[x] = self.blank()
            self.cells[self.y] = row
        elif f == 'J':
            if a0 == 2:
                self.cells = [[self.blank()] * self.cols for _ in range(self.rows)]
            else: raise AssertionError('ED %s not modelled' % p)
        elif f == 'r':
            self.top = max(a0, 1) - 1
            self.bot = min(args[1] if len(args) > 1 and args[1] else self.rows, self.rows) - 1
            self.y = self.x = 0
        elif f == 'S': self.scroll_up(max(a0, 1))
        elif f == 'T': self.scroll_down(max(a0, 1))
        elif f in 'LM':
            if self.top <= self.y <= self.bot:
                (self.scroll_down if f == 'L' else self.scroll_up)(max(a0, 1), self.y, self.bot)
        elif f == 'A': self.y = max(0, self.y - max(a0, 1))
        elif f == 'B': self.y = min(self.rows - 1, self.y + max(a0, 1))
        elif f == 'C': self.x = min(self.cols - 1, self.x + max(a0, 1))
        elif f == 'D': self.x = max(0, self.x - max(a0, 1))
        elif f == 'G': self.x = min(max(a0, 1), self.cols) - 1
        elif f == 'd': self.y = min(max(a0, 1), self.rows) - 1
        elif f == 'q': pass
        else: raise AssertionError('CSI %s%s not modelled' % (p, f))

    def sgr(self, a):
        k = 0
        while k < len(a):
            v = a[k]
            if v == 0: self.fg = self.bg = None
            elif v in (38, 48) and k + 4 < len(a) and a[k + 1] == 2:
                rgb = '%02x%02x%02x' % tuple(a[k + 2:k + 5])
                if v == 38: self.fg = rgb
                else: self.bg = rgb
                k += 4
            elif v == 39: self.fg = None
            elif v == 49: self.bg = None
            k += 1

class Tern:
    def __init__(self, tern, argv, env):
        self.term = Term(COLS, ROWS)
        pid, fd = pty.fork()
        if pid == 0:
            os.environ.update(env)
            os.execvp(tern, [tern] + argv)
        fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', ROWS, COLS, 0, 0))
        self.pid, self.fd = pid, fd

    def read(self, quiet, most=5.0):
        out = b''
        end = time.monotonic() + most
        while time.monotonic() < end:
            r, _, _ = select.select([self.fd], [], [], quiet)
            if not r: break
            try: d = os.read(self.fd, 1 << 20)
            except OSError: break
            out += d
        return out

    def key(self, k, quiet=0.08):
        """Sends k; returns (bytes, the screens a terminal could show)."""
        os.write(self.fd, k)
        data = self.read(quiet)
        shown = [self.term.snap()]
        for t in self.term.tokens(data):
            self.term.apply(t)
            if not self.term.sync: shown.append(self.term.snap())
        return data, shown

    def close(self):
        try: os.kill(self.pid, 9); os.waitpid(self.pid, 0)
        except OSError: pass

FAILS = []

def report(what, ok, detail=''):
    print(('ok   ' if ok else 'FAIL ') + what)
    if not ok:
        FAILS.append(what)
        if detail: print(detail)

def text_of(t, snap):
    return '\n'.join(t.text(snap))

def walk(name, tern, argv, env, setup=b'', presses=60, wait=b'', budget=BUDGET):
    """G, then k PRESSES times, then j as many; checks each key's frames."""
    t = Tern(tern, argv, env)
    try:
        t.key(b'', quiet=0.8)
        if wait:
            end = time.monotonic() + 10
            while wait.decode() not in '\n'.join(t.term.text()) and time.monotonic() < end: t.key(b'', quiet=0.3)
        if setup: t.key(setup, quiet=0.4)
        t.key(b'G', quiet=0.4)
        t.key(b'\x1b[24~', quiet=0.3)
        torn = stale = 0
        sizes = []
        first = {}
        for i, k in enumerate([b'k'] * presses + [b'j'] * presses):
            data, shown = t.key(k)
            before, after = shown[0], shown[-1]
            bad = [s for s in shown if s != before and s != after]
            if bad:
                torn += 1
                first.setdefault('torn', (k, before, bad[0], after))
            _, full = t.key(b'\x1b[24~')
            if full[-1] != after:
                stale += 1
                first.setdefault('stale', (k, after, full[-1]))
            # A key that moved the view: the top row changed.
            if before[0] != after[0]: sizes.append(len(data))
        sizes.sort()
        p = lambda q: sizes[min(len(sizes) - 1, int(q * len(sizes)))] if sizes else 0
        print('%s: %d keys, %d scrolled the view; bytes per scroll p50 %d, p99 %d, max %d' % (name, 2 * presses, len(sizes), p(0.5), p(0.99), sizes[-1] if sizes else 0))
        det = ''
        if 'torn' in first:
            k, b, m, a = first['torn']
            det = 'after %r a terminal could show this between frames:\n%s' % (k, text_of(t.term, m))
        report('%s: no half-drawn or half-shifted screen (torn on %d keys)' % (name, torn), torn == 0, det)
        det = ''
        if 'stale' in first:
            k, a, f = first['stale']
            det = 'after %r:\n%s\na full redraw:\n%s' % (k, text_of(t.term, a), text_of(t.term, f))
        report('%s: every frame equals a full redraw (%d differ)' % (name, stale), stale == 0, det)
        report('%s: the view scrolled' % name, len(sizes) > presses // 2)
        report('%s: a one-line scroll writes at most %d bytes (max %d)' % (name, budget, sizes[-1] if sizes else 0), bool(sizes) and sizes[-1] <= budget)
        # Idle, a Tern whose screen did not change writes nothing (the varv
        # views redraw on a timer: no cursor hide, show or reshape).
        t.read(0.3, 0.5)
        idle = t.read(1.2, 1.2)
        report('%s: idle for a second, it writes nothing (%d bytes)' % (name, len(idle)), len(idle) == 0, repr(idle[:200]))
    finally:
        t.close()

def transcript():
    """An Org transcript as varv's views draw one: headings, prose, links,
    frames, a table and wide characters."""
    out = ['W566 transcript   i or C-n write  TAB result  RET open path  gr reload  q close']
    for i in range(120):
        out += ['* [Mail %04d] [T407 reply p-%d]' % (i, i),
                '  - When this reply is handled, run (super-answered! "p-%d").' % i,
                '  ╭─ clojure',
                '    (super-note! "step %d: *bold* and ~code~ and [[https://example.com/%d][a link]]")' % (i, i),
                '  ╰─',
                '  ╭─ result',
                '    => nil',
                '  ╰─',
                '    The text wraps here at the window, %s.' % ('a sentence of words ' * (i % 4)),
                '    | col | 値 |', '    |-----+----|', '    | %d | 漢字 |' % i, '']
    return '\n'.join(out) + '\n'

def plain():
    return ''.join('%d %s\n' % (i, 'lorem ipsum dolor ' * (i % 6)) for i in range(2000))

def main():
    args = sys.argv[1:]
    tern = os.path.abspath(args[0] if args else 'rel/tern')
    d = tempfile.mkdtemp(prefix='tern-scroll.')
    try:
        for x in ('home', 'cfg/tern', 'run', 'state'): os.makedirs(os.path.join(d, x))
        with open(os.path.join(d, 'cfg/tern/init.clj'), 'w') as f:
            f.write('(ns user.config (:require [tern.api :as t]))\n'
                    '(t/command! "full-redraw" "Draw every cell again." #(do (tern.core/invalidate) (tern.core/redraw)))\n'
                    '(t/bind! :normal "<f12>" "full-redraw")\n')
        with open(os.path.join(d, 'plain.txt'), 'w') as f: f.write(plain())
        with open(os.path.join(d, 'transcript.org'), 'w') as f: f.write(transcript())
        env = {'HOME': os.path.join(d, 'home'), 'TERN_LEADER': '/dev/null', 'TERM': 'xterm-256color',
               'XDG_CONFIG_HOME': os.path.join(d, 'cfg'), 'XDG_RUNTIME_DIR': os.path.join(d, 'run'),
               'XDG_STATE_HOME': os.path.join(d, 'state')}
        if '--real' in args:
            view = args[args.index('--real') + 1]
            real = dict(env, HOME=os.environ['HOME'], XDG_STATE_HOME=os.environ.get('XDG_STATE_HOME', os.path.join(os.environ['HOME'], '.local/state')), TERN_VARV=view)
            # Your own transcripts run wider than these: the budget is
            # the side by side one.
            walk('varv %s' % view, tern, [], real, presses=80, wait=b'NORMAL', budget=BUDGET_SIDE)
        else:
            os.chdir(d)
            walk('plain file', tern, ['plain.txt'], env)
            walk('Org transcript', tern, ['transcript.org'], env)
            walk('Org transcript, two windows', tern, ['transcript.org'], env, setup=b':split\r')
            walk('plain file, side by side', tern, ['plain.txt'], env, setup=b':vsplit\r', budget=BUDGET_SIDE)
    finally:
        shutil.rmtree(d, ignore_errors=True)
    if FAILS:
        print('%d failed' % len(FAILS)); sys.exit(1)
    print('all scroll frame checks pass')

main()
