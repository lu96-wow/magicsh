#!/usr/bin/env python3
"""Real-pty integration test for the main-screen shell REPL (main.rkt)."""
import os
import select
import sys
import time

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'support'))
from pty_harness import Terminal, spawn_pty, exit_code, Checker, ROWS, COLS

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))


def main():
    master, pid = spawn_pty(['racket', 'main.rkt'], ROWS, COLS, cwd=ROOT)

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

    # (send, expected_prompt_count_after)
    steps = [
        (b'echo hello world\r', 2),
        (b'echo abc | tr a-z A-Z\r', 3),
        (b'/bin/echo -n PARTIAL\r', 4),
        (b'cd /tmp; pwd\r', 5),
        (b'false || echo fallback\r', 6),
        (b'echo "line1\r', None),
        (b'line2"\r', 7),
        (b'echo ok; false\r', 8),
    ]
    si = 0
    step_sent_at = 0.0
    ctrlc_stage = 0
    sleep_sent_at = 0.0

    def prompt_count():
        return sum(1 for l in term.lines() if l.startswith('magicsh$'))

    try:
        while True:
            if time.time() - start > 30:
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
            if si < len(steps):
                send, want = steps[si]
                if want is None:
                    if pc >= 6 and now - step_sent_at > 0.1:
                        write_master(send)
                        si += 1
                        step_sent_at = now
                elif pc >= want - 1 and now - step_sent_at > 0.08:
                    write_master(send)
                    si += 1
                    step_sent_at = now
            elif ctrlc_stage == 0 and pc >= 8:
                write_master(b'sleep 5\r')
                ctrlc_stage = 1
                sleep_sent_at = now
            elif ctrlc_stage == 1 and now - sleep_sent_at > 0.6:
                write_master(b'\x03')
                ctrlc_stage = 2
            elif ctrlc_stage == 2 and pc >= 9:
                write_master(b'exit 0\r')
                ctrlc_stage = 3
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
    c.check('shell exited 0', code == 0 and not timed_out)
    c.check('alternate screen never used', not term.alt_used)
    c.check('mouse tracking never enabled',
            b'\x1b[?1000h' not in raw_all and b'\x1b[?1006h' not in raw_all)
    c.check('DSR used after foreground commands', term.dsr_count >= 5)
    lines = term.lines()

    def has_line(sub):
        return any(sub in l for l in lines)

    c.check('builtin echo output', has_line('hello world'))
    c.check('builtin | external pipeline', has_line('ABC'))
    c.check('no-newline foreground reclaim', has_line('PARTIAL'))
    c.check('cd + pwd', has_line('/tmp'))
    c.check('|| control operator', has_line('fallback'))
    c.check('multiline quote continuation', has_line('line1') and has_line('line2'))
    c.check('; and false status', has_line('ok'))
    c.check('Ctrl+C returns to prompt after child', prompt_count() >= 9)
    c.check('prompt still active at end', any(l.startswith('magicsh$') for l in lines))

    if c.failures:
        sys.stderr.write('lines=%r\n' % (lines,))
        sys.stderr.write('exitcode=%r si=%r ctrlc=%r\n' % (code, si, ctrlc_stage))
    sys.exit(c.finish('shell pty checks'))


if __name__ == '__main__':
    main()
