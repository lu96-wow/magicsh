#!/usr/bin/env python3
"""Real-pty smoke test for demo/repl-demo.rkt."""
import os
import select
import sys
import time

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'support'))
from pty_harness import Terminal, spawn_pty, exit_code, Checker, ROWS, COLS

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))


def main():
    master, pid = spawn_pty(['racket', 'demo/repl-demo.rkt'],
                            ROWS, COLS, cwd=ROOT)

    def write_master(data):
        try:
            os.write(master, data)
        except OSError:
            pass

    term = Terminal(ROWS, COLS, write_master)
    raw_all = bytearray()
    start = time.time()
    status = None
    timed_out = False
    phase = 0
    last_action = 0.0
    script = [
        b'hello world',
        b'\x1b[1;5D',   # Ctrl+Left -> word-left
        b'-',
        b'\r',
        b'partial\r',
        b'quit\r',
    ]

    def prompt_count():
        return sum(1 for l in term.lines() if l.startswith('magicsh$'))

    try:
        while True:
            if time.time() - start > 20:
                timed_out = True
                break
            r, _, _ = select.select([master], [], [], 0.05)
            if r:
                try:
                    data = os.read(master, 4096)
                except OSError:
                    data = b''
                if not data:
                    break
                raw_all += data
                term.feed(data)
            now = time.time()
            pc = prompt_count()
            if phase == 0 and pc >= 1:
                write_master(script[0]); phase = 1; last_action = now
            elif phase in (1, 2) and now - last_action > 0.15:
                write_master(script[phase]); phase += 1; last_action = now
            elif phase == 3 and now - last_action > 0.15:
                write_master(script[3]); phase = 4; last_action = now
            elif phase == 4 and pc >= 2:
                write_master(script[4]); phase = 5; last_action = now
            elif phase == 5 and pc >= 3:
                write_master(script[5]); phase = 6; last_action = now
            done, st = os.waitpid(pid, os.WNOHANG)
            if done == pid:
                status = st
                while True:
                    r, _, _ = select.select([master], [], [], 0.05)
                    if not r:
                        break
                    try:
                        data = os.read(master, 4096)
                    except OSError:
                        break
                    if not data:
                        break
                    raw_all += data
                    term.feed(data)
                break
    finally:
        if timed_out and status is None:
            try:
                os.kill(pid, 9)
            except OSError:
                pass
        if status is None:
            try:
                _, status = os.waitpid(pid, 0)
            except OSError:
                status = 0
    try:
        os.close(master)
    except OSError:
        pass

    c = Checker()
    code = exit_code(status)
    c.check('demo exited 0', code == 0 and not timed_out)
    c.check('alternate screen never used', not term.alt_used)
    c.check('mouse tracking never enabled',
            b'\x1b[?1000h' not in raw_all and b'\x1b[?1006h' not in raw_all)
    c.check('DSR used for buoy refresh', term.dsr_count >= 3)
    lines = term.lines()
    c.check('Ctrl+Left word navigation',
            any('magicsh$ hello -world' in l for l in lines))
    c.check('foreground handoff output',
            any('[racket demo] would run: hello -world' in l for l in lines))
    c.check('partial reclaim added newline',
            any(l == 'partial output (no newline)' for l in lines))
    c.check('quit committed', any('magicsh$ quit' in l for l in lines))
    c.check('bye printed after close', any('bye.' in l for l in lines))
    sys.exit(c.finish('demo pty checks'))


if __name__ == '__main__':
    main()
