#!/usr/bin/env python3
"""Real-pty integration test for job control in main.rkt."""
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
    phase = 0
    phase_at = start
    wait_sent_at = None
    notice_seen = False

    def prompt_count():
        return sum(1 for l in term.lines() if l.startswith('magicsh$'))

    try:
        while True:
            if time.time() - start > 35:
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
                write_master(b'sleep 5\r'); phase = 1; phase_at = now
            elif phase == 1 and now - phase_at > 0.5:
                write_master(b'\x1a'); phase = 2; phase_at = now
            elif phase == 2 and pc >= 2:
                write_master(b'jobs\r'); phase = 3; phase_at = now
            elif phase == 3 and pc >= 3:
                write_master(b'bg %1\r'); phase = 4; phase_at = now
            elif phase == 4 and pc >= 4:
                write_master(b'jobs\r'); phase = 5; phase_at = now
            elif phase == 5 and pc >= 5:
                write_master(b'fg %1\r'); phase = 6; phase_at = now
            elif phase == 6 and now - phase_at > 0.4:
                write_master(b'\x03'); phase = 7; phase_at = now
            elif phase == 7 and pc >= 6:
                write_master(b'jobs; echo JOBS-END\r'); phase = 8; phase_at = now
            elif phase == 8 and pc >= 7:
                write_master(b'sleep 0.25 &\r'); phase = 9; phase_at = now
            elif phase == 9 and pc >= 8:
                wait_sent_at = now
                write_master(b'wait\r'); phase = 10; phase_at = now
            elif phase == 10 and pc >= 9:
                wait_elapsed = now - (wait_sent_at or now)
                write_master(b'jobs; echo WAIT-END\r'); phase = 11; phase_at = now
            elif phase == 11 and pc >= 10:
                write_master(b'sleep 0.15 &\r'); phase = 12; phase_at = now
            elif phase == 12:
                if any('Done' in l and 'sleep 0.15' in l for l in term.lines()):
                    notice_seen = True
                    write_master(b'jobs; echo NOTICE-END\r')
                    phase = 13; phase_at = now
            elif phase == 13 and pc >= 12:
                write_master(b'exit 0\r'); phase = 14; phase_at = now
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
    lines = term.lines()
    text_all = '\n'.join(lines)

    def has_line(sub):
        return any(sub in l for l in lines)

    def slice_after_last(marker):
        idx = None
        for i, l in enumerate(lines):
            if marker in l:
                idx = i
        return lines[idx:] if idx is not None else []

    c.check('shell exited 0', code == 0 and not timed_out)
    c.check('alternate screen never used', not term.alt_used)
    c.check('mouse tracking never enabled',
            b'\x1b[?1000h' not in raw_all and b'\x1b[?1006h' not in raw_all)
    c.check('Ctrl+Z returned prompt', phase >= 3)
    c.check('stopped job notification/line', 'Stopped' in text_all and 'sleep 5' in text_all)
    c.check('jobs shows Stopped', has_line('Stopped') and has_line('sleep 5'))
    c.check('bg resumed job', has_line('sleep 5 &'))
    c.check('jobs shows Running', has_line('Running') and has_line('sleep 5'))
    c.check('fg + Ctrl+C returned prompt', phase >= 8)
    jobs_slice = slice_after_last('jobs; echo JOBS-END')
    c.check('completed fg job removed from jobs',
            any('JOBS-END' in l for l in jobs_slice)
            and not any('[1]' in l for l in jobs_slice))
    c.check('second background job launched', has_line('[2]'))
    c.check('wait blocked until background finished',
            phase >= 11 and wait_sent_at is not None and wait_elapsed >= 0.12)
    wait_slice = slice_after_last('jobs; echo WAIT-END')
    c.check('jobs empty after wait',
            any('WAIT-END' in l for l in wait_slice)
            and not any('sleep 0.25' in l for l in wait_slice))
    c.check('background completion noticed while idle', notice_seen)
    notice_slice = slice_after_last('jobs; echo NOTICE-END')
    c.check('notified done job pruned from jobs',
            any('NOTICE-END' in l for l in notice_slice)
            and not any('sleep 0.15' in l for l in notice_slice))

    if c.failures:
        sys.stderr.write('lines=%r\n' % (lines,))
        sys.stderr.write('phase=%r timed_out=%r exitcode=%r\n'
                         % (phase, timed_out, code))
    sys.exit(c.finish('job control pty checks'))


if __name__ == '__main__':
    main()
