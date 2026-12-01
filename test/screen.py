"""Tern in a pty, read back as a screen: a small terminal emulator over
what Tern writes (cursor moves, SGR colours, text), so tests can check the
cells, their colours and the cursor. Run a named check:
    python3 -I test/screen.py wrap rel/tern
Each check prints what it saw and exits 1 on a failure."""
import os, pty, select, sys, time, fcntl, termios, struct, tempfile, re, shutil

class Screen:
    def __init__(self, cmd, cols=60, rows=16, env=None, cwd=None):
        self.cols, self.rows = cols, rows
        self.cells = [[' '] * cols for _ in range(rows)]
        self.fg = [[None] * cols for _ in range(rows)]
        self.y = self.x = 0
        self.cur_fg = None
        self.pend = b''
        pid, fd = pty.fork()
        if pid == 0:
            os.environ.update(env or {})
            if cwd: os.chdir(cwd)
            os.execvp(cmd[0], cmd)
        fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', rows, cols, 0, 0))
        self.pid, self.fd = pid, fd

    def pump(self, quiet=0.15, most=3.0):
        end = time.monotonic() + most
        while time.monotonic() < end:
            r, _, _ = select.select([self.fd], [], [], quiet)
            if not r:
                return
            try:
                self.feed(os.read(self.fd, 1 << 16))
            except OSError:
                return

    def feed(self, data):
        s = self.pend + data
        self.pend = b''
        i = 0
        while i < len(s):
            c = s[i]
            if c == 0x1b:
                if i + 1 >= len(s):
                    self.pend = s[i:]
                    return
                k = s[i + 1]
                if k == ord('['):
                    m = re.compile(rb'\[([0-9;:?<=>]*)([ -/]*)([@-~])').match(s, i + 1)
                    if not m:
                        self.pend = s[i:]
                        return
                    self.csi(m.group(1).decode(), m.group(3).decode())
                    i = m.end()
                    continue
                if k in (ord(']'), ord('_'), ord('P')):
                    j = s.find(b'\x1b\\', i)
                    b = s.find(b'\x07', i)
                    ends = [e for e in (j + 2 if j >= 0 else -1, b + 1 if b >= 0 else -1) if e > 0]
                    if not ends:
                        self.pend = s[i:]
                        return
                    i = min(ends)
                    continue
                i += 2
                continue
            if c < 0x20:
                if c == 13: self.x = 0
                elif c == 10: self.y = min(self.y + 1, self.rows - 1)
                i += 1
                continue
            n = 1 if c < 0x80 else 2 if c < 0xe0 else 3 if c < 0xf0 else 4
            if i + n > len(s):
                self.pend = s[i:]
                return
            ch = s[i:i + n].decode('utf-8', 'replace')
            i += n
            if 0x300 <= ord(ch) <= 0x36f or 0xfe00 <= ord(ch) <= 0xfe0f:
                continue
            if self.y < self.rows and self.x < self.cols:
                self.cells[self.y][self.x] = ch
                self.fg[self.y][self.x] = self.cur_fg
            self.x += 1

    def csi(self, p, f):
        args = [int(a) if a.isdigit() else 0 for a in re.split('[;:]', p)] if p and p[0] not in '?<=>' else []
        if f == 'H':
            self.y = max((args[0] if args else 1), 1) - 1
            self.x = max((args[1] if len(args) > 1 else 1), 1) - 1
        elif f == 'm':
            if not args or args[0] == 0 and len(args) == 1:
                self.cur_fg = None
            k = 0
            while k < len(args):
                if args[k] == 38 and k + 4 < len(args) and args[k + 1] == 2:
                    self.cur_fg = '%02x%02x%02x' % tuple(args[k + 2:k + 5])
                    k += 5
                elif args[k] == 48 and k + 4 < len(args):
                    k += 5
                else:
                    k += 1
        elif f == 'J' and (args[:1] == [2]):
            self.cells = [[' '] * self.cols for _ in range(self.rows)]

    def send(self, keys, gap=0.03):
        for ch in keys:
            os.write(self.fd, ch.encode() if isinstance(ch, str) else ch)
            time.sleep(gap)
            self.pump(quiet=0.02, most=0.2)
        self.pump()

    def text(self, y):
        return ''.join(self.cells[y])

    def dump(self):
        return '\n'.join('%2d|%s|' % (y, self.text(y)) for y in range(self.rows))

    def status(self):
        return self.text(self.rows - 2)

    def line_col(self):
        m = re.search(r'(\d+):(\d+)\s*$', self.status())
        return (int(m.group(1)), int(m.group(2))) if m else None

    def close(self):
        try:
            os.kill(self.pid, 9)
            os.waitpid(self.pid, 0)
        except OSError:
            pass

FAILS = []

def check(what, ok, scr=None):
    print(('ok   ' if ok else 'FAIL ') + what)
    if not ok:
        FAILS.append(what)
        if scr: print(scr.dump())

def words_of(rows):
    return ' '.join(' '.join(r.split()) for r in rows).split()

def wrap_check(tern):
    d = tempfile.mkdtemp(prefix='tern-screen.')
    doc = ' '.join(['the quick brown fox jumps over the lazy dog'] * 6)
    big = 'word ' * 3000
    path = os.path.join(d, 'sample.txt')
    with open(path, 'w') as f:
        f.write('(ns sample)\n' + doc + '\nshort\n' + big + '\nlast line\n')
    os.makedirs(os.path.join(d, 'home'))
    scr = Screen([os.path.abspath(tern), 'sample.txt'], 60, 16, {'HOME': os.path.join(d, 'home'), 'TERN_LEADER': '/dev/null'}, cwd=d)
    try:
        scr.pump(most=5)
        gut = 2
        check('starts unwrapped: line 2 on one row, cut at the edge', scr.text(1)[gut:].rstrip() == doc[:58], scr)
        scr.send(' tw')
        rows = [scr.text(y)[gut:] for y in range(1, 6)]
        check('SPC t w wraps line 2 onto rows no wider than the window', all(len(r.rstrip()) <= 58 for r in rows) and scr.text(2)[gut:].strip() != 'short', scr)
        # Rows 1.. hold line 2 until the row that starts with short.
        k = next(y for y in range(1, 14) if scr.text(y)[gut:].startswith('short'))
        check('wrapped rows break between words, losing none', words_of([scr.text(y)[gut:] for y in range(1, k)]) == doc.split(), scr)
        check('the line takes ' + str(k - 1) + ' rows', k - 1 == 5, scr)
        scr.send('jj')
        check('j twice from line 1 lands on line 2 row 2', scr.line_col()[0] == 2 and scr.y == 2, scr)
        scr.send('j')
        check('j again stays on line 2, row 3', scr.line_col()[0] == 2 and scr.y == 3, scr)
        scr.send('4G$')
        lc = scr.line_col()
        check('$ on the 15,000-byte line shows its end with the cursor on screen', lc == (4, len(big)) and 0 <= scr.y < 14 and 'word' in scr.text(scr.y), scr)
        scr.send('j')
        check('j from the long line end goes to line 5', scr.line_col()[0] == 5 and scr.text(scr.y)[gut:].startswith('last line'), scr)
        scr.send('k')
        check('k goes back to the long line', scr.line_col()[0] == 4, scr)
        scr.send('ggdj')
        check('dj stays linewise: two lines deleted', scr.text(0)[gut:].startswith('short'), scr)
        scr.send('ugg tl')
        g2 = scr.text(1)[:6]
        check('with numbers on, a wrapped line shows its number on its first row only', '2' in g2 and scr.text(2)[:6].strip() == '' and scr.text(2)[6:].strip() != '', scr)
        scr.send(' tl tl tw')
        check('SPC t w again: unwrapped', scr.text(1)[gut:].rstrip() == doc[:58], scr)
    finally:
        scr.close()

def wrap_org_check(tern):
    # Org hides link markup off the cursor's line; wrapped rows are laid out
    # by what shows, so a table row with a link stays one row.
    d = tempfile.mkdtemp(prefix='tern-screen.')
    shutil.copy('test/org/sample.org', os.path.join(d, 's.org'))
    os.makedirs(os.path.join(d, 'home'))
    scr = Screen([os.path.abspath(tern), 's.org'], 50, 20, {'HOME': os.path.join(d, 'home'), 'TERN_LEADER': '/dev/null'}, cwd=d)
    try:
        scr.pump(most=5)
        scr.send(' tw')
        y = next((y for y in range(18) if scr.text(y)[2:].startswith('| Notes')), None)
        check('Org: a wrapped table row with a concealed link stays one row', y is not None and scr.text(y).rstrip().endswith('|') and scr.text(y + 1).strip() == '', scr)
    finally:
        scr.close()

if __name__ == '__main__':
    {'wrap': lambda t: (wrap_check(t), wrap_org_check(t))}[sys.argv[1]](sys.argv[2])
    sys.exit(1 if FAILS else 0)
