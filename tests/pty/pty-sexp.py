#!/usr/bin/env python3
"""Real-pty integration test for s-expression input mode and evaluation."""
import os
import select
import sys
import time

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'support'))
from pty_harness import Terminal, spawn_pty, exit_code, Checker, ROWS, COLS

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))


class Session:
    def __init__(self):
        self.master, self.pid = spawn_pty(['racket', 'main.rkt'],
                                           ROWS, COLS, cwd=ROOT)
        self.raw = bytearray()
        self.term = Terminal(ROWS, COLS, self.write)
        self.status = None

    def write(self, data):
        try:
            os.write(self.master, data)
        except OSError:
            pass

    def pump(self, timeout=0.05):
        r, _, _ = select.select([self.master], [], [], timeout)
        if r:
            try:
                data = os.read(self.master, 4096)
            except OSError:
                data = b''
            if data:
                self.raw += data
                self.term.feed(data)
        try:
            done, st = os.waitpid(self.pid, os.WNOHANG)
            if done == self.pid:
                self.status = st
        except ChildProcessError:
            if self.status is None:
                self.status = 0

    def wait_for(self, pred, timeout=5.0):
        t0 = time.time()
        while time.time() - t0 < timeout:
            self.pump(0.05)
            if self.status is not None:
                break
            if pred():
                return True
        return pred()

    def lines(self):
        return self.term.lines()

    def has_line(self, text, exact=False):
        return any((l == text if exact else text in l) for l in self.lines())

    def wait_line(self, text, exact=False, timeout=5.0):
        return self.wait_for(lambda: self.has_line(text, exact), timeout)

    def send(self, data):
        self.write(data)

    def close(self):
        if self.status is None:
            try:
                os.kill(self.pid, 9)
            except OSError:
                pass
            try:
                _, st = os.waitpid(self.pid, 0)
                self.status = st
            except OSError:
                self.status = 0
        try:
            os.close(self.master)
        except OSError:
            pass


def main():
    c = Checker()
    s = Session()
    try:
        c.check('reached shell prompt', s.wait_line('magicsh$'))

        # entering '(' switches to s-exp mode prompt and bracket colors
        s.send(b'(')
        c.check('leading ( switches to s-exp prompt',
                s.wait_line('magicsh(sexp)>'))

        # unbalanced: Enter edits, inserts newline, does not execute
        s.send(b'+ 1\r')
        time.sleep(0.25)
        s.pump(0.1)
        c.check('unbalanced Enter stays editing',
                s.has_line('magicsh(sexp)> (+ 1')
                and not s.has_line('user break'))
        c.check('unbalanced Enter did not run shell',
                not any(l == '3' for l in s.lines()))
        s.send(b' 2)\r')
        c.check('balanced at end submits and prints 3',
                s.wait_line('3', exact=True))
        c.check('returns to shell prompt after eval',
                s.wait_line('magicsh$'))
        c.check('bracket depth background rendered',
                b'48;2;36;40;58' in s.raw)
        c.check('matched bracket bold rendered',
                b'\x1b[1;' in s.raw or b';1;' in s.raw)

        # balanced but cursor not at end: Enter inserts newline, no submit
        s.send(b'(+ 20 22)')
        time.sleep(0.2)
        s.pump(0.05)
        s.send(b'\x1b[D\x1b[D\x1b[D\r')
        time.sleep(0.3)
        s.pump(0.1)
        c.check('balanced mid-cursor Enter does not print 42',
                not any(l == '42' for l in s.lines())
                and s.has_line('magicsh(sexp)>'))
        s.send(b'\x05\r')   # Ctrl+E -> end, then Enter
        c.check('after moving to end Enter submits',
                s.wait_line('42', exact=True))
        c.check('shell prompt returned', s.wait_line('magicsh$'))

        # persistent namespace like Racket REPL
        s.send(b'(define x 40)\r')
        c.check('define returns to shell prompt', s.wait_line('magicsh$'))
        s.send(b'(+ x 2)\r')
        c.check('definition persists across submissions',
                s.wait_line('42', exact=True))
        s.wait_line('magicsh$')

        # builtin commands are environment lambdas callable/composable directly
        s.send(b'(echo "lambda-echo")\r')
        c.check('builtin echo lambda prints output',
                s.wait_line('lambda-echo', exact=True))
        s.wait_line('magicsh$', exact=True)
        s.send(b'(sh-run/string (sh-pipe (echo "lam") (sh-cmd "tr" "a-z" "A-Z")))\r')
        c.check('builtin echo composes in sh-pipe',
                s.wait_line('"LAM\\n"', exact=True))
        s.wait_line('magicsh$', exact=True)

        # brackets inside string/comment do not affect matching
        s.send(b'(list "(" ; )\r')
        time.sleep(0.25)
        s.pump(0.1)
        c.check('Enter in unclosed string stays editing',
                not any(l == 'magicsh$' for l in s.lines()))
        # cancel resets buffer and returns to shell prompt
        s.send(b'\x03')
        c.check('cancel in s-exp mode returns shell prompt',
                s.wait_line('magicsh$'))

        # shell mode still works normally
        s.send(b'echo shell-ok\r')
        c.check('shell mode unaffected', s.wait_line('shell-ok', exact=True))
        c.check('shell prompt returned after shell command',
                s.wait_line('magicsh$', exact=True))

        s.send(b'exit 0\r')
        s.wait_for(lambda: False, 3.0)
        c.check('clean exit 0',
                s.status is not None and exit_code(s.status) == 0)
    finally:
        s.close()
    sys.exit(c.finish('s-exp input pty checks'))


if __name__ == '__main__':
    main()
