#!/usr/bin/env python3
"""Real-pty test for main-screen buoy + cooked/raw handoff + DSR reclaim.

Spawns demo/handoff-driver.rkt inside a real pty. The fake terminal answers
capability probes and DSR queries from the shared ANSI emulator, sends real
typed input when requested, and checks visible screen / scrollback / modes.
"""
import os
import select
import sys
import termios
import time

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'support'))
from pty_harness import Terminal, spawn_pty, exit_code, Checker

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
ROWS, COLS = 20, 80


def main():
    master, pid = spawn_pty(['racket', 'demo/handoff-driver.rkt'],
                            ROWS, COLS, cwd=ROOT)

    def write_master(data):
        try:
            os.write(master, data)
        except OSError:
            pass

    term = Terminal(ROWS, COLS, write_master)
    raw_all = bytearray()
    input_sent = False
    start = time.time()
    status = None
    timed_out = False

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
                if (not input_sent) and (b'MAGICSH_INPUT_READY' in raw_all):
                    input_sent = True
                    try:
                        os.write(master, b'echo hi\r')
                    except OSError:
                        pass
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
    termios_after = None
    try:
        attrs = termios.tcgetattr(master)
        lflag = attrs[3]
        termios_after = (bool(lflag & termios.ICANON),
                         bool(lflag & termios.ECHO))
    except Exception:
        termios_after = None
    try:
        os.close(master)
    except OSError:
        pass

    c = Checker()
    code = exit_code(status)
    c.check('driver exited 0', code == 0 and not timed_out)
    if code != 0 or timed_out:
        sys.stderr.write('driver exit=%s timeout=%s raw_tail=%r\n' %
                         (code, timed_out, bytes(raw_all[-2000:])))
        sys.stderr.write('lines=%r\n' % (term.lines(),))
    c.check('input marker seen and input sent', input_sent)
    c.check('DSR answered multiple times', term.dsr_count >= 6)
    c.check('alternate screen never enabled', not term.alt_used)
    c.check('no 1049h in raw output', b'\x1b[?1049h' not in raw_all)
    c.check('no 47h in raw output', b'\x1b[?47h' not in raw_all)
    c.check('no 1047h in raw output', b'\x1b[?1047h' not in raw_all)
    c.check('capability probe saw 1049 supported', 1049 in term.modes_seen)
    c.check('paste disabled for handoff', b'\x1b[?2004l' in raw_all)
    c.check('paste re-enabled after handoff', raw_all.count(b'\x1b[?2004h') >= 2)
    c.check('main-screen session never captures mouse (wheel/selection native)',
            b'\x1b[?1000h' not in raw_all and b'\x1b[?1006h' not in raw_all)
    if termios_after is not None:
        c.check('pty cooked mode restored (ICANON+ECHO)',
                termios_after == (True, True))

    lines = term.lines()
    sb = term.scrollback

    def has_line(sub):
        return any(sub in ln for ln in lines)

    def has_sb(sub):
        return any(sub in ln for ln in sb)

    c.check('progress header went to scrollback', has_sb('MAGICSH PTY HANDOFF'))
    c.check('history line went to scrollback', has_sb('HISTORY-LINE-1'))
    c.check('committed input line rendered',
            has_line('test$ echo hi') or has_sb('test$ echo hi'))
    c.check('program A line1 rendered', has_line('PROG-A'))
    c.check('program A line2 at col 0 (OPOST CRLF)',
            any(ln == 'PROG-A2' or ln.startswith('PROG-A2') for ln in lines))
    c.check('no staircase after LF without CR',
            not any(ln.startswith('      PROG-A2') for ln in lines))
    c.check('partial program B output preserved', has_line('PARTIAL'))
    c.check('program B reclaim newline placed prompt on next line',
            has_line('test$ prog-b'))
    c.check('program C moved cursor output preserved', has_line('PROG-C'))
    c.check('phase C committed command line', has_line('test$ prog-c'))
    c.check('exception handoff output preserved', has_line('THROW-PART'))
    c.check('phase D committed command line', has_line('test$ throw-cmd'))
    c.check('phase E committed command line', has_line('test$ bottom-cmd'))
    c.check('bottom scroll preserved BOTTOM-PART', has_line('BOTTOM-PART'))
    c.check('bottom newline scrolled into scrollback', len(sb) >= 3)
    c.check('final prompt visible', has_line('test$'))
    c.check('PTY-OK printed after session exit', has_line('PTY-OK'))
    sys.exit(c.finish('handoff pty checks'))


if __name__ == '__main__':
    main()
