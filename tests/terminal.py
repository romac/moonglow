"""Run after lake build && lake test. Uses only the Python standard library."""

import fcntl
import os
import pty
import select
import struct
import subprocess
import termios
import time
from contextlib import contextmanager


def resize(fd, width, height):
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", height, width, 0, 0))


def settings(fd):
    attrs = termios.tcgetattr(fd)
    # macOS sets PENDIN on a transition back to canonical mode.
    attrs[3] &= ~getattr(termios, "PENDIN", 0)
    return attrs


@contextmanager
def terminal(name, *args, status=0):
    master, slave = pty.openpty()
    resize(slave, 80, 24)
    before = settings(slave)

    def expect(marker, keys=b""):
        if keys:
            os.write(master, keys)
        data = b""
        deadline = time.monotonic() + 3
        while marker not in data:
            remaining = deadline - time.monotonic()
            if remaining <= 0 or not select.select([master], [], [], remaining)[0]:
                raise AssertionError((marker, data))
            data += os.read(master, 65536)
        return data

    try:
        proc = subprocess.Popen(
            [".lake/build/bin/" + name, *args], stdin=slave, stdout=slave, stderr=slave
        )
        try:
            yield expect, slave, proc
            assert proc.wait(timeout=3) == status
            assert before == settings(slave)
        finally:
            if proc.poll() is None:
                proc.kill()
                proc.wait()
    finally:
        os.close(master)
        os.close(slave)


with terminal("counter") as (expect, fd, proc):
    assert b"\x1b[?1049h" in expect(b"q quit")
    changed = expect(b"32m1", b"+")
    assert b"Counter" not in changed and b"\x1b[2J" not in changed
    expect(b"7m[ + ]", b"\t")
    expect(b"32m2", b"\r")
    expect(b"32m3", b"\x1b[A")
    expect(b"32m2", b"\x1b[<0;36;13M")
    resize(fd, 30, 12)
    assert b"\x1b[5;15H" in expect(b"q quit")
    assert b"\x1b[?25h" in expect(b"\x1b[?1049l", b"q")

with terminal("tests", "--terminal") as (expect, fd, proc):
    expect(b"\x1b[1;1H7")
    expect(b"\x1b[1;1H12", b"\x1b[200~5\x1b[201~")
    expect(b"\x1b[?1049l", b"\x03")

with terminal("counter") as (expect, fd, proc):
    expect(b"q quit")
    proc.terminate()
    expect(b"\x1b[?1049l")

with terminal("counter", status=1) as (expect, fd, proc):
    expect(b"q quit")
    assert b"\x1b[?1049l" in expect(b"Incomplete bracketed paste", b"\x1b[200~")

with terminal("dashboard") as (expect, fd, proc):
    assert b"SIM" in expect(b"Events")
    # Step 256 advances to 257 without a full-screen repaint.
    assert b"\x1b[2J" not in expect(b"\x1b[1;79H7")
    expect(b"PAUSED", b"p")
    expect(b"linear", b"2")
    expect(b"128", b"+")
    expect(b"step ", b"\x1b[D")
    expect(b" LR ", b"\x1b[<65;20;10M")
    expect(b"Filter", b"/warn\r")
    resize(fd, 42, 16)
    assert b"WARN" in expect(b"Filter")
    expect(b"\x1b[?1049l", b"q")

with terminal("gallery") as (expect, fd, proc):
    assert b"Widget gallery" in expect(b"listView")
    expect(b"\x1b[23;13H2", b"\t\x1b[B\r")
    expect(b"tree", b"\x1b[Z\x1b[B")
    expect(b"Widget.lean", b"\t\x1b[C")
    expect(b"Type to filter", b"\x1b[Z\x1b[B")
    expect(b"\x1b[?25h", b"\t")
    expect(b"requested", b"rt\r")
    expect(b"\x1b[?1049l", b"\x1b")

with terminal("gallery") as (expect, fd, proc):
    expect(b"listView")
    # Image is immediately before the final Form example.
    assert b"\x1b_G" not in expect(b"Kitty graphics", b"\x1b[F\x1b[A")
    chunks = expect(b"\x1b_Gq=2,m=0;", b"\t ")
    assert b"\x1b_Ga=T,I=1,C=1,f=24,s=64,v=32" in chunks
    assert b"q=2,m=1;" in chunks
    assert b"\x1b_Ga=d,d=N,I=1,q=2" in expect(b"\x1b[?1049l", b"\x1b")

print("Terminal input, gallery, dashboard, resize, commands, and restoration passed.")
