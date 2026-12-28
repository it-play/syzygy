"""Opens an installed Syzygy in a real terminal, asks for help and leaves. Usage: terminal_check.py COMMAND"""
import fcntl, os, pty, select, struct, sys, tempfile, termios, time

home = tempfile.mkdtemp()
with open(os.path.join(home, "config.edn"), "w") as config:
    config.write('{:provider "claude"}')
child, terminal = pty.fork()
if child == 0:
    # The terminal gets its size before the program asks for it.
    time.sleep(0.5)
    os.environ.update(SYZYGY_HOME=home, TERM="xterm-256color")
    os.chdir(home)
    os.execv(sys.argv[1], [sys.argv[1]])
fcntl.ioctl(terminal, termios.TIOCSWINSZ, struct.pack("HHHH", 30, 100, 0, 0))
modes = lambda: termios.tcgetattr(terminal)[3] & (termios.ICANON | termios.ECHO)
before, seen = modes(), b""


def wait(text):
    global seen
    end = time.time() + 40
    while text not in seen:
        if time.time() > end or not select.select([terminal], [], [], 40)[0]:
            sys.exit(f"{text!r} did not appear in {seen!r}")
        seen += os.read(terminal, 65536)
    seen = b""


wait("Type a message".encode())
wait("❯ ".encode())
assert modes() == 0, "single keys are not read"
os.write(terminal, "/he".encode())
wait("show this list".encode())
os.write(terminal, b"\r")
wait(b"Ctrl-D, or Ctrl-C twice, leaves.")
os.write(terminal, b"\x04")
wait(b"\x1b[?2004l")
for _ in range(100):
    if modes() == before:
        break
    time.sleep(0.05)
else:
    sys.exit("the terminal was not restored")
_, status = os.waitpid(child, 0)
sys.exit(os.waitstatus_to_exitcode(status))
