#!/usr/bin/env python3
"""Shared real-pty test harness for magicsh integration tests.

Provides:
  * ``Terminal`` -- a small in-memory ANSI/OSC/DSR terminal emulator used as
    the parent side of a pty. It answers capability probes and cursor queries
    (DSR), records alternate-screen / mouse-tracking use, and exposes the
    visible grid plus scrollback.
  * ``spawn_pty`` -- fork/exec a command on a fresh controlling pty.
  * ``exit_code`` -- decode a ``waitpid`` status into a shell-style code.
"""

import fcntl
import os
import pty
import struct
import termios

ROWS, COLS = 24, 80


class Terminal:
    def __init__(self, rows, cols, write_cb):
        self.rows = rows
        self.cols = cols
        self.grid = [[' '] * cols for _ in range(rows)]
        self.r = 0
        self.c = 0
        self.wrap_pending = False
        self.top = 0
        self.bottom = rows - 1
        self.scrollback = []
        self.state = 'ground'
        self.buf = bytearray()
        self.osc = bytearray()
        self.dcs = bytearray()
        self.saved = (0, 0)
        self.alt_active = False
        self.alt_used = False
        self.title = ''
        self.modes_seen = set()
        self.dsr_count = 0
        self.write_cb = write_cb

    def write(self, data):
        try:
            self.write_cb(data)
        except OSError:
            pass

    def send(self, text):
        self.write(text.encode('latin1') if isinstance(text, str) else text)

    def feed(self, data):
        for b in data:
            self.step(b)

    def scroll_up(self, n=1):
        for _ in range(n):
            dropped = self.grid[self.top]
            if self.top == 0:
                self.scrollback.append(''.join(dropped).rstrip())
            for r in range(self.top, self.bottom):
                self.grid[r] = self.grid[r + 1]
            self.grid[self.bottom] = [' '] * self.cols

    def scroll_down(self, n=1):
        for _ in range(n):
            for r in range(self.bottom, self.top, -1):
                self.grid[r] = self.grid[r - 1]
            self.grid[self.top] = [' '] * self.cols

    def index(self):
        if self.r == self.bottom:
            self.scroll_up(1)
        else:
            self.r = min(self.rows - 1, self.r + 1)

    def put_char(self, ch):
        if self.wrap_pending or self.c >= self.cols:
            self.c = 0
            self.index()
            self.wrap_pending = False
        self.grid[self.r][self.c] = ch
        if self.c + 1 >= self.cols:
            self.wrap_pending = True
            self.c = self.cols - 1
        else:
            self.c += 1

    def step(self, b):
        if self.state == 'ground':
            if b == 27:
                self.state = 'esc'
            elif b == 13:
                self.c = 0
                self.wrap_pending = False
            elif b == 10:
                self.index()
                self.wrap_pending = False
            elif b == 8:
                self.c = max(0, self.c - 1)
                self.wrap_pending = False
            elif b == 9:
                self.c = min(self.cols - 1, ((self.c // 8) + 1) * 8)
            elif b < 32:
                pass
            else:
                self.put_char(chr(b))
        elif self.state == 'esc':
            if b == 91:      # [
                self.state = 'csi'
                self.buf = bytearray()
            elif b == 93:    # ]
                self.state = 'osc'
                self.osc = bytearray()
            elif b == 80:    # P DCS
                self.state = 'dcs'
                self.dcs = bytearray()
            elif b == 55:    # 7 save
                self.saved = (self.r, self.c)
                self.state = 'ground'
            elif b == 56:    # 8 restore
                self.r, self.c = self.saved
                self.wrap_pending = False
                self.state = 'ground'
            elif b == 77:    # M reverse index
                if self.r == self.top:
                    self.scroll_down(1)
                else:
                    self.r = max(0, self.r - 1)
                self.state = 'ground'
            elif b == 68:    # D index
                self.index()
                self.state = 'ground'
            elif b == 69:    # E next line
                self.c = 0
                self.index()
                self.state = 'ground'
            else:
                self.state = 'ground'
        elif self.state == 'csi':
            if 0x40 <= b <= 0x7e:
                payload = self.buf.decode('latin1')
                self.buf = bytearray()
                self.state = 'ground'
                self.process_csi(payload, chr(b))
            else:
                self.buf.append(b)
        elif self.state == 'osc':
            if b == 7:
                self.process_osc(self.osc.decode('latin1'))
                self.state = 'ground'
            elif b == 27:
                self.state = 'osc_esc'
            else:
                self.osc.append(b)
        elif self.state == 'osc_esc':
            if b == 92:      # backslash -> ST
                self.process_osc(self.osc.decode('latin1'))
                self.state = 'ground'
            elif b == 27:
                pass
            else:
                self.osc.append(27)
                self.osc.append(b)
                self.state = 'osc'
        elif self.state == 'dcs':
            if b == 27:
                self.state = 'dcs_esc'
            else:
                self.dcs.append(b)
        elif self.state == 'dcs_esc':
            if b == 92:
                self.state = 'ground'
            elif b != 27:
                self.dcs.append(27)
                self.dcs.append(b)
                self.state = 'dcs'

    def process_osc(self, payload):
        if payload.startswith('10;'):
            if payload[3:] == '?':
                self.write(b'\x1b]10;rgb:ffff/ffff/ffff\x1b\\')
        elif payload.startswith('2;'):
            self.title = payload[2:]

    def clamp_row(self, v):
        return max(0, min(self.rows - 1, v))

    def clamp_col(self, v):
        return max(0, min(self.cols - 1, v))

    def process_csi(self, payload, final):
        private = ''
        s = payload
        if s and s[0] in '?><=!':
            private = s[0]
            s = s[1:]

        # DECRQM request: ?<mode>$p. Advertise full capability including
        # alt-screen (1049) so tests can prove it is never enabled by default.
        if private == '?' and final == 'p' and '$' in s:
            mode_s = s.split('$')[0]
            try:
                mode = int(mode_s)
            except ValueError:
                mode = -1
            self.modes_seen.add(mode)
            val = 1 if mode in (1000, 1002, 1003, 1006, 2004, 1049, 2026) else 2
            self.send('\x1b[?%d;%d$y' % (mode, val))
            return

        if final == 'c' and private == '':
            self.send('\x1b[?1;2c')       # DA1
            return
        if final == 'c' and private == '>':
            self.send('\x1b[>0;95;0c')    # DA2
            return
        if final == 'q' and private == '>':
            self.send(b'\x1bP>|TestTerm 1.0\x1b\\')  # XTVERSION
            return
        if final == 'u' and private == '?':
            self.send('\x1b[?0u')         # kitty flags
            return
        if final == 'n' and private == '':
            if s == '6':
                self.dsr_count += 1
                self.send('\x1b[%d;%dR' % (self.r + 1, self.c + 1))
            elif s == '5':
                self.send('\x1b[0n')
            return

        def params():
            if not s:
                return []
            out = []
            for part in s.split(';'):
                try:
                    out.append(int(part) if part else None)
                except ValueError:
                    out.append(None)
            return out

        if final in 'Hf':
            ps = params()
            r = ps[0] if len(ps) > 0 and ps[0] else 1
            c = ps[1] if len(ps) > 1 and ps[1] else 1
            self.r = self.clamp_row(r - 1)
            self.c = self.clamp_col(c - 1)
            self.wrap_pending = False
        elif final == 'A':
            ps = params()
            n = ps[0] if ps and ps[0] else 1
            self.r = max(0, self.r - n)
            self.wrap_pending = False
        elif final == 'B':
            ps = params()
            n = ps[0] if ps and ps[0] else 1
            self.r = min(self.rows - 1, self.r + n)
            self.wrap_pending = False
        elif final == 'C':
            ps = params()
            n = ps[0] if ps and ps[0] else 1
            self.c = min(self.cols - 1, self.c + n)
            self.wrap_pending = False
        elif final == 'D':
            ps = params()
            n = ps[0] if ps and ps[0] else 1
            self.c = max(0, self.c - n)
            self.wrap_pending = False
        elif final == 'G':
            ps = params()
            n = ps[0] if ps and ps[0] else 1
            self.c = self.clamp_col(n - 1)
            self.wrap_pending = False
        elif final == 'd':
            ps = params()
            n = ps[0] if ps and ps[0] else 1
            self.r = self.clamp_row(n - 1)
            self.wrap_pending = False
        elif final == 'J':
            ps = params()
            mode = ps[0] if ps and ps[0] else 0
            if mode == 2:
                for r in range(self.rows):
                    self.grid[r] = [' '] * self.cols
        elif final == 'K':
            ps = params()
            mode = ps[0] if ps and ps[0] else 0
            if mode == 0:
                for c in range(self.c, self.cols):
                    self.grid[self.r][c] = ' '
            elif mode == 2:
                self.grid[self.r] = [' '] * self.cols
        elif final == 'r':
            ps = params()
            top = ps[0] if len(ps) > 0 and ps[0] else 1
            bot = ps[1] if len(ps) > 1 and ps[1] else self.rows
            self.top = self.clamp_row(top - 1)
            self.bottom = self.clamp_row(bot - 1)
            if self.top >= self.bottom:
                self.top, self.bottom = 0, self.rows - 1
            self.r, self.c = 0, 0
            self.wrap_pending = False
        elif final == 'S':
            ps = params()
            n = ps[0] if ps and ps[0] else 1
            self.scroll_up(n)
        elif final == 'L':
            ps = params()
            n = ps[0] if ps and ps[0] else 1
            for _ in range(n):
                for r in range(self.bottom, self.r, -1):
                    self.grid[r] = self.grid[r - 1]
                self.grid[self.r] = [' '] * self.cols
        elif final == 'M':
            ps = params()
            n = ps[0] if ps and ps[0] else 1
            for _ in range(n):
                for r in range(self.r, self.bottom):
                    self.grid[r] = self.grid[r + 1]
                self.grid[self.bottom] = [' '] * self.cols
        elif final in ('h', 'l') and private == '?':
            on = (final == 'h')
            for part in s.split(';'):
                try:
                    mode = int(part)
                except ValueError:
                    continue
                if mode in (1049, 47, 1047):
                    if on:
                        self.alt_active = True
                        self.alt_used = True
                    else:
                        self.alt_active = False
        elif final == 's':
            self.saved = (self.r, self.c)
        elif final == 'u':
            self.r, self.c = self.saved
            self.wrap_pending = False

    def lines(self):
        return [''.join(row).rstrip() for row in self.grid]


def spawn_pty(argv, rows=ROWS, cols=COLS, cwd=None):
    """Fork/exec argv on a new pty. Returns (master_fd, child_pid)."""
    master, slave = pty.openpty()
    fcntl.ioctl(slave, termios.TIOCSWINSZ,
                struct.pack('HHHH', rows, cols, 0, 0))
    pid = os.fork()
    if pid == 0:
        try:
            os.close(master)
            os.setsid()
            fcntl.ioctl(slave, termios.TIOCSCTTY, 0)
            os.dup2(slave, 0)
            os.dup2(slave, 1)
            os.dup2(slave, 2)
            if slave > 2:
                os.close(slave)
            env = os.environ.copy()
            env['TERM'] = 'xterm-256color'
            env['COLORTERM'] = 'truecolor'
            if cwd:
                os.chdir(cwd)
            os.execvpe(argv[0], argv, env)
        except BaseException as e:
            import sys
            sys.stderr.write(str(e) + '\n')
            os._exit(127)
    os.close(slave)
    return master, pid


def exit_code(status):
    """Decode a waitpid status into 0..255 (128+signal when signalled)."""
    if os.WIFEXITED(status):
        return os.WEXITSTATUS(status)
    if os.WIFSIGNALED(status):
        return 128 + os.WTERMSIG(status)
    return 255


class Checker:
    """Tiny named-check accumulator matching the test scripts' output style."""

    def __init__(self):
        self.checks = 0
        self.failures = 0

    def check(self, name, ok):
        self.checks += 1
        if not ok:
            self.failures += 1
            print('FAIL:', name)

    def finish(self, label):
        print('%s: %d, failures: %d' % (label, self.checks, self.failures))
        return 1 if self.failures else 0
