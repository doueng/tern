"""Tern in a pty, read back as a screen: a small terminal emulator over
what Tern writes (cursor moves, SGR colours, text), so tests can check the
cells, their colours and the cursor. Run a named check (wrap, reload, clipboard, popup);
test/rex_screen.clj has the wrap walk and Ctrl+j in a real Rex pane:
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
        elif f == 'r':
            # DECSTBM: the band SU and SD scroll (Tern's one-line scrolls).
            self.top = max(args[0] if args else 1, 1) - 1
            self.bot = min(args[1] if len(args) > 1 and args[1] else self.rows, self.rows) - 1
            self.y = self.x = 0
        elif f in 'ST':
            top, bot = getattr(self, 'top', 0), getattr(self, 'bot', self.rows - 1)
            for _ in range(max(args[0] if args else 1, 1)):
                for grid in (self.cells, self.fg):
                    blank = ' ' if grid is self.cells else None
                    if f == 'S':
                        del grid[top]; grid.insert(bot, [blank] * self.cols)
                    else:
                        del grid[bot]; grid.insert(top, [blank] * self.cols)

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

    def resize(self, cols, rows):
        # TIOCSWINSZ on the pty sends Tern SIGWINCH, as a window resize does.
        self.cols, self.rows = cols, rows
        self.cells = [[' '] * cols for _ in range(rows)]
        self.fg = [[None] * cols for _ in range(rows)]
        self.y = self.x = 0
        fcntl.ioctl(self.fd, termios.TIOCSWINSZ, struct.pack('HHHH', rows, cols, 0, 0))
        self.pump(quiet=0.3, most=3.0)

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

def wait_for(pred, most=5.0, scrs=()):
    end = time.monotonic() + most
    while time.monotonic() < end:
        for s in scrs: s.pump(quiet=0.05, most=0.2)
        if pred(): return True
        time.sleep(0.05)
    return pred()

def reload_check(tern):
    # Two Terns share one XDG_RUNTIME_DIR: SPC h r r in one reloads
    # both, a broken config keeps the old one and says file:line, and a
    # refresh request restarts a Tern on a new build in place, same pid,
    # its file reopened at its cursor, while a busy one refuses.
    d = tempfile.mkdtemp(prefix='tern-reload.')
    run, cfg, home, bin_ = (os.path.join(d, x) for x in ('run', 'cfg', 'home', 'bin'))
    for x in (run, os.path.join(cfg, 'tern'), home, bin_): os.makedirs(x)
    shutil.copy(os.path.abspath(tern), os.path.join(bin_, 'tern'))
    # Rex runs the Inbox's Tern as argv[0] varv, which on PATH is varv's CLI.
    with open(os.path.join(bin_, 'varv'), 'w') as f: f.write('#!/bin/sh\necho NOT-TERN; sleep 30\n')
    os.chmod(os.path.join(bin_, 'varv'), 0o755)
    init = os.path.join(cfg, 'tern', 'init.clj')
    def write_init(v, extra=''):
        with open(init, 'w') as f:
            f.write('(ns user.config (:require [tern.api :as t]))\n(t/reload-on-save! false)\n'
                    '(t/command! "hi" "" #(t/message "hi-%s"))\n(t/bind! :normal "SPC z z" "hi")\n%s' % (v, extra))
    write_init('v1')
    for n in ('a', 'b'):
        with open(os.path.join(d, n + '.txt'), 'w') as f: f.write(''.join('%s line %d\n' % (n, i) for i in range(1, 20)))
    env = {'HOME': home, 'TERN_LEADER': '/dev/null', 'XDG_RUNTIME_DIR': run, 'XDG_CONFIG_HOME': cfg,
           'XDG_STATE_HOME': os.path.join(d, 'state'), 'PATH': bin_ + ':' + os.environ.get('PATH', '')}
    a = Screen(['tern', 'a.txt'], 120, 12, env, cwd=d)
    b = Screen(['bash', '-c', 'exec -a varv tern b.txt'], 120, 12, env, cwd=d)
    msg = lambda s: s.text(s.rows - 1)
    reg = lambda s: os.path.join(run, 'tern', '%d.edn' % s.pid)
    try:
        a.pump(most=5); b.pump(most=5)
        check('both Terns register', wait_for(lambda: os.path.exists(reg(a)) and os.path.exists(reg(b)), scrs=(a, b)))
        b.send(' zz')
        check('SPC z z runs the v1 command', 'hi-v1' in msg(b), b)
        write_init('v2')
        b.pump(quiet=0.3, most=1.5)
        b.send(' zz')
        check('with reload-on-save off, a save waits', 'hi-v1' in msg(b), b)
        a.send(' hrr')
        check('SPC h r r says it reloaded, and that one other Tern did too', 'config reloaded' in msg(a) and '1 other Tern too' in msg(a), a)
        wait_for(lambda: False, most=1.5, scrs=(b,))
        b.send(' zz')
        check('the other Tern reloaded: SPC z z runs v2', 'hi-v2' in msg(b), b)
        write_init('v3', '\n(this-is-not-defined)\n')
        a.send(' hrr')
        check('a broken config: the error names init.clj:6 and keeps the old one',
              'kept the old config' in msg(a) and 'init.clj:6: Unable to resolve symbol' in msg(a), a)
        a.send(' zz')
        check('the old config still runs', 'hi-v2' in msg(a), a)
        write_init('v4')
        # A new build: a new file where the launcher (tern on PATH) points.
        os.remove(os.path.join(bin_, 'tern'))
        shutil.copy(os.path.abspath(tern), os.path.join(bin_, 'tern'))
        a.send('5G')
        b.send('ix')
        with open(os.path.join(run, 'tern', 'request.edn'), 'w') as f: f.write('{:id "refresh-1" :op :refresh :from 1}')
        ok = wait_for(lambda: 'restarted on the new build' in msg(a), most=8, scrs=(a, b))
        check('a refresh request restarts the idle Tern on the new build', ok, a)
        check('in place: the same pid, its file back at line 5', os.path.exists('/proc/%d' % a.pid) and a.line_col() is not None and a.line_col()[0] == 5 and 'a line 5' in ''.join(a.text(y) for y in range(a.rows)), a)
        a.send(' zz')
        check('and it loaded the config as it is now', 'hi-v4' in msg(a), a)
        wait_for(lambda: 'refused' in open(reg(b)).read(), most=3, scrs=(b,))
        check('the Tern in Insert mode refuses and says so', 'busy' in open(reg(b)).read() and 'restart: busy' in msg(b), b)
        b.send('\x1b')
        b.send(' qr')
        ok = wait_for(lambda: 'restarted on the new build' in msg(b), most=8, scrs=(b,))
        check('SPC q r restarts it, keeping b.txt', ok and 'b.txt' in b.status(), b)
        argv0 = open('/proc/%d/cmdline' % b.pid).read().split('\0')[0]
        check('run as varv, it restarts as Tern, still named varv', os.path.realpath('/proc/%d/exe' % b.pid) == os.path.realpath(os.path.join(bin_, 'tern')) and argv0 == 'varv', b)
    finally:
        a.close(); b.close()
        shutil.rmtree(d, ignore_errors=True)

def clipboard_check(tern):
    # The unnamed register is the clipboard: y and d copy to it, p reads
    # it, and a bracketed paste (Cmd+V: roder's Shift+Insert, Ghostty's
    # paste_from_clipboard) puts what p would. A fake wl-copy and wl-paste
    # keep the clipboard in a file, so the test never touches the real one.
    d = tempfile.mkdtemp(prefix='tern-clip.')
    bin_, home, clip = (os.path.join(d, x) for x in ('bin', 'home', 'clip'))
    for x in (bin_, home): os.makedirs(x)
    for name, body in (('wl-copy', 'cat > "$CLIP"'), ('wl-paste', 'cat "$CLIP" 2>/dev/null')):
        with open(os.path.join(bin_, name), 'w') as f: f.write('#!/bin/sh\n' + body + '\n')
        os.chmod(os.path.join(bin_, name), 0o755)
    path = os.path.join(d, 'a.txt')
    env = {'HOME': home, 'TERN_LEADER': '/dev/null', 'WAYLAND_DISPLAY': 'fake', 'CLIP': clip,
           'XDG_RUNTIME_DIR': d, 'XDG_CONFIG_HOME': os.path.join(d, 'cfg'),
           'PATH': bin_ + ':' + os.environ.get('PATH', '')}
    def setup(txt, cb=None):
        with open(path, 'w') as f: f.write(txt)
        if cb is not None:
            with open(clip, 'w') as f: f.write(cb)
        scr.send([':e!\r', 'gg0'])
    def saved():
        scr.send([':w\r'])
        return open(path).read()
    def clip_now():
        return open(clip).read() if os.path.exists(clip) else None
    paste = lambda s: '\x1b[200~' + s + '\x1b[201~'
    base = 'one two\nthree\n'
    with open(path, 'w') as f: f.write(base)
    scr = Screen([os.path.abspath(tern), 'a.txt'], 60, 12, env, cwd=d)
    try:
        scr.pump(most=5)
        setup(base, '')
        scr.send('yy')
        check('yy copies the line to the clipboard, newline and all', clip_now() == 'one two\n', scr)
        scr.send('jp')
        check('p after yy puts it as a line below', saved() == 'one two\nthree\none two\n', scr)
        setup(base)
        scr.send('yy')
        scr.send(['j', paste('one two\n')])
        check('Cmd+V of that line puts it as p did', saved() == 'one two\nthree\none two\n', scr)
        setup(base, 'EXT')
        scr.send('p')
        check('p puts text copied elsewhere, charwise after the cursor', saved() == 'oEXTne two\nthree\n', scr)
        setup(base)
        scr.send([paste('EXT')])
        check('Cmd+V in normal mode is the same p', saved() == 'oEXTne two\nthree\n', scr)
        setup(base, 'L1\nL2\n')
        scr.send('P')
        check('P puts copied lines (ending in a newline) above', saved() == 'L1\nL2\none two\nthree\n', scr)
        setup(base)
        scr.send(['w', 'i', paste('A\nB'), '\x1b'])
        check('Cmd+V in insert mode inserts at the cursor', saved() == 'one A\nBtwo\nthree\n', scr)
        setup(base, 'NEW')
        scr.send('wviw')
        scr.send([paste('NEW')])
        check('Cmd+V over a visual selection replaces it, as p does', saved() == 'one NEW\nthree\n', scr)
        setup(base, '')
        scr.send('dw')
        check('dw copies the deleted word', clip_now() == 'one ', scr)
        setup(base, 'X')
        scr.send('jyiw')
        check('yiw copies the word', clip_now() == 'three', scr)
        scr.send('kP')
        check('and P puts it charwise', saved() == 'threeone two\nthree\n', scr)
        setup(base, 'KEEP')
        scr.send([':set noclipboard\r', 'yy', 'p'])
        check(':set noclipboard keeps yanks and p off the clipboard', clip_now() == 'KEEP' and saved() == 'one two\none two\nthree\n', scr)
        scr.send([' :', paste('describe-ke\n')])
        shown = '\n'.join(scr.text(y) for y in range(scr.rows))
        check('Cmd+V in a prompt types the text, a newline as a space', 'describe-ke _' in shown, scr)
        scr.send(['\x1b'])
    finally:
        scr.close()
        shutil.rmtree(d, ignore_errors=True)

def words_of(rows):
    return ' '.join(' '.join(r.split()) for r in rows).split()

def popup_check(tern):
    # Cmd+I's popup (TERN_VARV=popup): a message longer than the window
    # wraps on word boundaries within its width, wraps again when the
    # window resizes, j and k move by visual row, and C-n sends the text
    # exactly as typed, its own line break kept and no wrap breaks added.
    d = tempfile.mkdtemp(prefix='tern-popup.')
    cfg, home, state, src = (os.path.join(d, x) for x in ('cfg', 'home', 'state', 'varv-src'))
    for x in (os.path.join(cfg, 'tern'), home, state, src): os.makedirs(x)
    sent = os.path.join(d, 'sent.edn')
    with open(os.path.join(cfg, 'tern', 'init.clj'), 'w') as f:
        f.write('(ns user.config (:require [tern.api :as t] [tern.mod.varv :as varv]))\n(t/reload-on-save! false)\n(t/modules! :varv)\n'
                '(alter-var-root (var varv/say!) (constantly (fn [text to & [origin]] (spit %s (pr-str [text to origin])) {:to :router})))\n' % ('"' + sent + '"'))
    first = ' '.join(['please wrap this long message so the whole of it shows while typing'] * 2)
    msg = first + '\nand a second line'
    env = {'HOME': home, 'TERN_LEADER': '/dev/null', 'XDG_RUNTIME_DIR': d, 'XDG_CONFIG_HOME': cfg,
           'XDG_STATE_HOME': state, 'TERN_VARV': 'popup', 'TERN_VARV_SRC': src}
    scr = Screen([os.path.abspath(tern)], 40, 16, env, cwd=d)
    def body():
        rows = []
        for y in range(scr.rows - 2):
            r = scr.text(y)
            if r.strip() in ('', '~'): break
            rows.append(r)
        return rows
    try:
        scr.pump(most=5)
        scr.send([c if c != '\n' else '\r' for c in msg], gap=0.005)
        rows = body()
        check('popup: the long line wraps onto rows within 40 columns', len(rows) >= 5 and all(len(r.rstrip()) <= 40 for r in rows), scr)
        check('popup: wrapped rows break between words, losing none', words_of(rows) == msg.split(), scr)
        scr.send(['\x1b', 'gg', 'jjj'])
        scr.pump(quiet=0.3)
        # Line 1 fills rows 0 to 3: three j stay in it, one visual row each.
        check('popup: j moves by visual row within line 1', (scr.y, scr.x) == (3, 2), scr)
        scr.send(['kkk'])
        scr.pump(quiet=0.3)
        check('popup: k comes back to the first row', (scr.y, scr.x) == (0, 2), scr)
        scr.resize(28, 16)
        rows = body()
        check('popup: a resize to 28 columns wraps it again', len(rows) >= 7 and all(len(r.rstrip()) <= 28 for r in rows) and words_of(rows) == msg.split(), scr)
        scr.send(['\x0e'])
        check('popup: C-n sends the text unchanged', wait_for(lambda: os.path.exists(sent) and os.path.getsize(sent) > 0, scrs=(scr,))
              and open(sent).read() == '[%s :router :popup]' % ('"' + msg.replace('\n', '\\n') + '"'), scr)
    finally:
        scr.close()
        shutil.rmtree(d, ignore_errors=True)

if __name__ == '__main__':
    {'wrap': wrap_org_check, 'reload': reload_check,
     'clipboard': clipboard_check, 'popup': popup_check}[sys.argv[1]](sys.argv[2])
    sys.exit(1 if FAILS else 0)
