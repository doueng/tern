"""Tern against Neovim and Doom Emacs on the same file, each in a pty of
100x30: time until the file's marker line is on screen, the time from a
typed key to its echo (median of 30), and resident memory after that.
Prints one EDN map. Args: FILE TERN-BINARY. Helix is measured when hx is
on PATH."""
import os, pty, select, shutil, statistics, sys, time, fcntl, termios, struct

def rss_mb(pid):
    # The editor and its children (Emacs may start helpers).
    total = 0
    pids = [pid]
    while pids:
        p = pids.pop()
        try:
            with open(f'/proc/{p}/status') as f:
                for l in f:
                    if l.startswith('VmRSS:'):
                        total += int(l.split()[1])
            with open(f'/proc/{p}/task/{p}/children') as f:
                pids += [int(c) for c in f.read().split()]
        except OSError:
            pass
    return round(total / 1024, 1)

def read_until(fd, needle, timeout):
    buf = b''
    end = time.monotonic() + timeout
    while time.monotonic() < end:
        r, _, _ = select.select([fd], [], [], 0.01)
        if r:
            try:
                buf += os.read(fd, 65536)
            except OSError:
                return None
            if needle in buf:
                return buf
    return None

def drain(fd, quiet=0.05, most=1.0):
    # Reads until the screen is quiet, or for at most MOST seconds, since an
    # editor may redraw on a timer.
    end = time.monotonic() + most
    while time.monotonic() < end:
        r, _, _ = select.select([fd], [], [], quiet)
        if not r:
            return
        try:
            os.read(fd, 65536)
        except OSError:
            return

def measure(name, argv, env, marker, insert_key, esc=b'\x1b'):
    pid, fd = pty.fork()
    if pid == 0:
        os.environ.update(env)
        os.execvp(argv[0], argv)
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', 30, 100, 0, 0))
    t0 = time.monotonic()
    ok = read_until(fd, marker, 30)
    startup = (time.monotonic() - t0) * 1000
    drain(fd, 0.5)
    os.write(fd, insert_key)
    drain(fd, 0.3)
    lat, missed = [], 0
    for i in range(30):
        ch = b'qzxjkv'[i % 6:i % 6 + 1]
        t = time.monotonic()
        os.write(fd, ch)
        if read_until(fd, ch, 2) is None:
            missed += 1
        lat.append((time.monotonic() - t) * 1000)
        drain(fd, 0.02)
    os.write(fd, esc)
    drain(fd, 0.3)
    mem = rss_mb(pid)
    os.kill(pid, 9)
    os.waitpid(pid, 0)
    return {'startup-ms': round(startup, 1) if ok else None,
            # nil when a typed key never showed: insert mode did not open.
            'key-echo-ms-p50': round(statistics.median(lat), 3) if missed == 0 else None,
            'rss-mb': mem}

def main():
    path, tern = sys.argv[1], sys.argv[2]
    marker = b'MARKER-LINE'
    with open(path) as f:
        assert 'MARKER-LINE' in f.read(), 'the file needs a MARKER-LINE near its top'
    env = {'TERM': 'xterm-256color'}
    out = {}
    out['tern'] = measure('tern', [tern, path], env, marker, b'O')
    out['neovim'] = measure('neovim', ['nvim', path], env, marker, b'O')
    out['doom-emacs'] = measure('doom-emacs', ['emacs', '-nw', path], env, marker, b'O')
    if shutil.which('hx'):
        out['helix'] = measure('helix', ['hx', path], env, marker, b'O')
    print('{' + ' '.join(f':{k} {{' + ' '.join(f':{a} {"nil" if b is None else b}' for a, b in v.items()) + '}' for k, v in out.items()) + '}')

main()
