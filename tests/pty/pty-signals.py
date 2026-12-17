#!/usr/bin/env python3
"""Real-pty integration test for shell-owned signal policy.

Verifies:
  * shell blocks async/shutdown signals on its OS thread
  * spawned children get an empty signal mask and default dispositions
  * Ctrl+C / Ctrl+\\ during an in-process builtin (`wait`) cancel the command
    with status 130/131 without killing the shell or printing a Racket stack
  * SIGTERM/SIGHUP shut the shell down with 143/129, restore terminal state,
    and HUP live background jobs
"""
import os
import select
import signal
import sys
import time

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'support'))
from pty_harness import Terminal, spawn_pty, exit_code, Checker, ROWS, COLS

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))


def read_status(pid):
    try:
        text = open(f'/proc/{pid}/status').read()
    except OSError:
        return {}
    out = {}
    for line in text.splitlines():
        if ':' in line:
            k, v = line.split(':', 1)
            out[k.strip()] = v.strip()
    return out


def sigmask_hex(status, key):
    try:
        return int(status.get(key, '0'), 16)
    except ValueError:
        return 0


def has_signal(mask, signum):
    return bool(mask & (1 << (signum - 1)))


def child_pids(pid):
    try:
        text = open(f'/proc/{pid}/task/{pid}/children').read().strip()
        return [int(x) for x in text.split()] if text else []
    except OSError:
        return []


def proc_alive(pid):
    try:
        stat = open(f'/proc/{pid}/stat').read()
    except OSError:
        return False
    try:
        state = stat.rsplit(')', 1)[1].split()[0]
    except (IndexError, ValueError):
        return False
    return state not in ('Z', 'X')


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

    def prompts(self):
        return sum(1 for l in self.term.lines() if l.startswith('magicsh$'))

    def wait_for(self, pred, timeout=4.0):
        t0 = time.time()
        while time.time() - t0 < timeout:
            self.pump(0.05)
            if self.status is not None:
                break
            if pred():
                return True
        return pred()

    def wait_prompt(self, count, timeout=4.0):
        return self.wait_for(lambda: self.prompts() >= count, timeout)

    def wait_exit(self, timeout=4.0):
        self.wait_for(lambda: False, timeout)
        return self.status

    def send(self, data):
        try:
            os.write(self.master, data)
        except OSError:
            pass

    def close(self):
        if self.status is None:
            try:
                os.kill(self.pid, signal.SIGKILL)
            except OSError:
                pass
            try:
                _, st = os.waitpid(self.pid, 0)
                self.status = st
            except OSError:
                self.status = 0
        for cpid in child_pids(self.pid):
            try:
                os.kill(cpid, signal.SIGKILL)
            except OSError:
                pass
        try:
            os.close(self.master)
        except OSError:
            pass


def test_ctrl_c_and_quit_during_wait(c):
    s = Session()
    try:
        c.check('shell reached prompt', s.wait_prompt(1))
        st = read_status(s.pid)
        blk = sigmask_hex(st, 'SigBlk')
        c.check('shell blocks SIGHUP', has_signal(blk, signal.SIGHUP))
        c.check('shell blocks SIGINT', has_signal(blk, signal.SIGINT))
        c.check('shell blocks SIGQUIT', has_signal(blk, signal.SIGQUIT))
        c.check('shell blocks SIGTERM', has_signal(blk, signal.SIGTERM))
        c.check('shell blocks SIGCHLD', has_signal(blk, signal.SIGCHLD))

        s.send(b'sleep 5 &\r')
        c.check('background job started', s.wait_prompt(2))
        cpid = None
        s.wait_for(lambda: bool(child_pids(s.pid)), 2.0)
        cs = child_pids(s.pid)
        if cs:
            cpid = cs[0]
        if cpid:
            time.sleep(0.15)
            cst = read_status(cpid)
            c.check('child signal mask cleared',
                    sigmask_hex(cst, 'SigBlk') == 0)
            c.check('child ignored signals cleared',
                    sigmask_hex(cst, 'SigIgn') == 0)

        # Ctrl+C while `wait` builtin runs in-process in cooked mode.
        s.send(b'wait\r')
        time.sleep(0.4)
        s.send(b'\x03')
        c.check('Ctrl+C during wait returns prompt', s.wait_prompt(3))
        c.check('Ctrl+C did not kill shell', s.status is None)
        c.check('Ctrl+C produced no Racket user break',
                b'user break' not in s.raw)
        s.send(b'echo status=$?\r')
        c.check('interrupted wait status is 130',
                s.wait_for(lambda: any('status=130' in l
                                       for l in s.term.lines()), 2.0)
                and s.wait_prompt(4))

        s.send(b'jobs\r')
        c.check('background job still listed after interrupted wait',
                s.wait_prompt(5)
                and any('sleep 5' in l for l in s.term.lines()))

        # Ctrl+\\ during `wait` (SIGQUIT) also cancels, never aborts shell.
        s.send(b'wait\r')
        time.sleep(0.3)
        s.send(b'\x1c')
        c.check('Ctrl+\\ during wait returns prompt', s.wait_prompt(6))
        s.send(b'echo qstatus=$?\r')
        c.check('interrupted wait status is 131',
                s.wait_for(lambda: any('qstatus=131' in l
                                       for l in s.term.lines()), 2.0)
                and s.wait_prompt(7))
        c.check('no user break after Ctrl+\\', b'user break' not in s.raw)
        c.check('shell alive after Ctrl+\\', s.status is None)

        s.send(b'exit 0\r')
        st2 = s.wait_exit()
        c.check('shell exits normally 0', st2 is not None and exit_code(st2) == 0)
    finally:
        s.close()


def test_shutdown_signal(sig, expected_code, c):
    s = Session()
    cpid = None
    try:
        c.check(f'SIG{sig}: reached prompt', s.wait_prompt(1))
        s.send(b'sleep 30 &\r')
        c.check(f'SIG{sig}: background job started', s.wait_prompt(2))
        s.wait_for(lambda: bool(child_pids(s.pid)), 2.0)
        cs = child_pids(s.pid)
        if cs:
            cpid = cs[0]
        s.send(b'echo partial')
        time.sleep(0.15)
        s.pump(0.02)
        try:
            os.kill(s.pid, getattr(signal, 'SIG' + sig))
        except OSError:
            pass
        st = s.wait_exit()
        code = exit_code(st) if st is not None else None
        c.check(f'SIG{sig}: exit code {expected_code}', code == expected_code)
        c.check(f'SIG{sig}: no Racket user break', b'user break' not in s.raw)
        c.check(f'SIG{sig}: terminal cleanup sequences emitted',
                b'\x1b[?25h' in s.raw and b'\x1b[0m' in s.raw)
        if cpid:
            s.wait_for(lambda: not proc_alive(cpid), 1.5)
            c.check(f'SIG{sig}: background job HUPed', not proc_alive(cpid))
    finally:
        if cpid:
            try:
                os.kill(cpid, signal.SIGKILL)
            except OSError:
                pass
        s.close()


def main():
    c = Checker()
    test_ctrl_c_and_quit_during_wait(c)
    test_shutdown_signal('TERM', 143, c)
    test_shutdown_signal('HUP', 129, c)
    sys.exit(c.finish('signal policy pty checks'))


if __name__ == '__main__':
    main()
