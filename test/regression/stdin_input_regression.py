#!/usr/bin/env python3
"""Exercise compiled stdin streams and real terminal key/secret input."""
import os
import pathlib
import pty
import select
import signal
import subprocess
import sys
import tempfile
import termios
import time
import darkc_cache


def main():
    compiler = str(pathlib.Path(sys.argv[1]).resolve())
    cache = darkc_cache.flags(compiler)
    with tempfile.TemporaryDirectory(prefix='dark-stdin-') as directory:
        root = pathlib.Path(directory)
        programs = {
            'key': '''let k = Builtin.stdinReadKey () in
let report = $"{Stdlib.Cli.Stdin.KeyRead.toString k}|{k.keyChar}|{Stdlib.Int64.toString k.repeat}" in
let _ = Stdlib.Cli.Posix.fdWrite (Stdlib.Cli.Posix.Fd { __fd = 2z }) (Stdlib.String.toBlob report) in
0L''',
            'keys': '''let (a, pending) = Stdlib.Cli.Stdin.readKey (Stdlib.Cli.Stdin.Input.nothing ()) in
let (b, _) = Stdlib.Cli.Stdin.readKey pending in
let report = $"{Stdlib.Cli.Stdin.KeyRead.toString a}:{Stdlib.Int64.toString a.repeat}|{Stdlib.Cli.Stdin.KeyRead.toString b}:{Stdlib.Int64.toString b.repeat}" in
let _ = Stdlib.Cli.Posix.fdWrite (Stdlib.Cli.Posix.Fd { __fd = 2z }) (Stdlib.String.toBlob report) in
0L''',
            'input': '''let a = Builtin.stdinReadInput -1L in
let b = Builtin.stdinReadInput -1L in
let c = Builtin.stdinReadInput 200L in
let report = $"{Stdlib.Blob.toHex a}|{Stdlib.Blob.toHex b}|{Stdlib.Blob.toHex c}" in
let _ = Stdlib.Cli.Posix.fdWrite (Stdlib.Cli.Posix.Fd { __fd = 2z }) (Stdlib.String.toBlob report) in
0L''',
            'raw': '''let _ = Builtin.ioTerminalMode 0L true Stdlib.Option.Option.None in
let show (r: Stdlib.Result.Result<Blob, Int64>) : String = match r with | Ok b -> Stdlib.Blob.toHex b | Error e -> "E" + Stdlib.Int64.toString e in
let ready (r: Stdlib.Result.Result<Blob, Int64>) : String = match r with | Ok b -> (if Stdlib.String.endsWith (Stdlib.Blob.toHex b) "0000" then "-" else "+") | Error e -> "E" + Stdlib.Int64.toString e in
let p = Builtin.syscallPoll [(0z, 1L)] -1L in
let a = Builtin.syscallRead 0z 4096L in
let q = Builtin.syscallPoll [(0z, 1L)] -1L in
let b = Builtin.syscallRead 0z 1L in
let c = Builtin.syscallRead 0z 4096L in
let d = Builtin.syscallPoll [(0z, 1L)] 50L in
let _ = Builtin.ioTerminalMode 0L false Stdlib.Option.Option.None in
let report = ready p + show a + "|" + ready q + show b + "|" + show c + "|" + ready d in
let _ = Stdlib.Cli.Posix.fdWrite (Stdlib.Cli.Posix.Fd { __fd = 2z }) (Stdlib.String.toBlob report) in
0L''',
            'rawresize': '''let _ = Builtin.ioTerminalMode 0L true Stdlib.Option.Option.None in
let a = Builtin.syscallPoll [(0z, 1L)] -1L in
let _ = Builtin.ioTerminalMode 0L false Stdlib.Option.Option.None in
let report = (match a with | Ok _ -> "ready" | Error e -> "E" + Stdlib.Int64.toString e) in
let _ = Stdlib.Cli.Posix.fdWrite (Stdlib.Cli.Posix.Fd { __fd = 2z }) (Stdlib.String.toBlob report) in
0L''',
            'secret': '''let value = Stdlib.Cli.Stdin.readSecret () in
let _ = Stdlib.Cli.Posix.fdWrite (Stdlib.Cli.Posix.Fd { __fd = 2z }) (Stdlib.String.toBlob value) in
0L''',
            'all': '''let value = Stdlib.Cli.Stdin.readAll () |> Stdlib.Result.withDefault "" in
let _ = Builtin.print value in
0L''',
            'split': '''let a = Builtin.stdinReadExactly 1z in
let b = Builtin.stdinReadExactly 1z in
let c = Builtin.stdinReadAll () in
let _ = Stdlib.Cli.Posix.fdWrite (Stdlib.Cli.Posix.Fd { __fd = 1z }) (Stdlib.String.toBlob (a + "|" + b + "|" + c)) in
0L''',
            'held': '''let _ = Builtin.ioTerminalMode 1L true (Stdlib.Option.Option.Some (Stdlib.String.toBlob "<bye>")) in
let _ = Builtin.syscallPoll [(0z, 1L)] -1L in
0L''',
            'heldexit': '''let _ = Builtin.ioTerminalMode 1L true (Stdlib.Option.Option.Some (Stdlib.String.toBlob "<bye>")) in
0L''',
            'heldcrash': '''let _ = Builtin.ioTerminalMode 1L true (Stdlib.Option.Option.Some (Stdlib.String.toBlob "<bye>")) in
let zero = Stdlib.List.length [1L] - 1L in
1L / zero''',
            'invalid': 'let _ = Builtin.stdinReadExactly -1z in 0L',
            'overflow': 'let _ = Builtin.stdinReadExactly 2147483648z in 0L',
        }
        binaries = {}
        batch = [compiler, "--batch", *cache, "-q", "--leak-check", "--"]
        for name, code in programs.items():
            source = root / (name + '.dark')
            source.write_text(code)
            binary = root / name
            batch.extend([str(source), str(binary)])
            binaries[name] = binary
        subprocess.run(batch, check=True, timeout=180)
        for payload in [b'', b'one\r\ntwo\n', '二😀e\u0301\n'.encode(), b'x' * 200000, b'\xffa\xe0\x80\x80']:
            print('stream bytes:', len(payload), flush=True)
            result = subprocess.run([binaries['all']], input=payload, capture_output=True, timeout=30)
            expected = payload.decode('utf-8', 'replace').encode()
            assert (result.returncode, result.stdout, result.stderr) == (0, expected, b''), result
        result = subprocess.run([binaries['all']], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                preexec_fn=lambda: os.close(0), timeout=15)
        assert result.returncode != 0 and b'errno 9' in result.stderr, result
        result = subprocess.run([binaries['split']], input='😀tail'.encode(), capture_output=True, timeout=15)
        assert (result.returncode, result.stdout, result.stderr) == (0, '�|�|tail'.encode(), b''), result
        for name in ['invalid', 'overflow']:
            result = subprocess.run([binaries[name]], input=b'', capture_output=True, timeout=15)
            assert result.returncode != 0 and b'out-of-range' in result.stderr and b'leaks:' not in result.stderr, result
        result = subprocess.run([binaries['key']], input=b'a', capture_output=True, timeout=15)
        assert (result.returncode, result.stderr) == (0, b'Escape||1'), result

        def terminal(name, payload=None, expected=b'', chunks=None, resize=False):
            master, slave = pty.openpty()
            original = termios.tcgetattr(slave)
            process = subprocess.Popen([binaries[name]], stdin=slave, stdout=slave, stderr=subprocess.PIPE)
            try:
                deadline = time.monotonic() + 15
                while termios.tcgetattr(slave)[3] & termios.ICANON:
                    assert process.poll() is None, process.communicate()
                    assert time.monotonic() < deadline, 'terminal reader never entered raw mode'
                    time.sleep(.005)
                if resize:
                    os.kill(process.pid, signal.SIGWINCH)
                elif chunks:
                    for chunk in chunks:
                        os.write(master, chunk)
                        time.sleep(.08)
                else:
                    os.write(master, payload)
                _, report = process.communicate(timeout=15)
                assert (process.returncode, report) == (0, expected), (name, payload, process.returncode, report)
                assert termios.tcgetattr(slave) == original, 'terminal attributes were not restored'
                output = b''
                while select.select([master], [], [], 0)[0]:
                    output += os.read(master, 4096)
                if name == 'secret':
                    assert output == b'\r\n', ('secret input was echoed', output)
            finally:
                if process.poll() is None:
                    process.kill()
                    process.wait()
                os.close(master)
                os.close(slave)

        for data, report in [(b'a', b'A|a|1'), (b'A', b'SHIFT+A|A|1'), (b'!', b'SHIFT+D1|!|1'), (b'\0', b'CTRL+Spacebar||1'), (b'\x03', b'CTRL+C||1'),
                             (b'\x1bx', b'ALT+X|x|1'), (b'\x1bX', b'ALT+SHIFT+X|X|1'), (b'\x1b\x03', b'ALT+CTRL+C||1'), (b'\x1b', b'Escape||1'),
                             (b'\x1b[A', b'UpArrow||1'), (b'\x1b[1;6D', b'CTRL+SHIFT+LeftArrow||1'),
                             (b'\x1b[15~', b'F5||1'), ('二😀\n'.encode(), 'Packet|二😀\n|1'.encode()),
                             (b'\x1b[B\x1b[B', b'DownArrow||2'), (b'\r\r', b'Enter|\n\n|1')]:
            terminal('key', data, report)
        terminal('keys', b'\x1b[B\x1b[B\r', b'DownArrow:2|Enter:1')
        terminal('key', expected=b'NoName||1', resize=True)
        terminal('input', expected=b'1B5B3C303B333B344D|61|', chunks=[b'\x1b[<0;3;4M', b'a'])
        terminal('raw', expected=b'+03|+78|79|-', chunks=[b'\x03', b'xy'])
        terminal('rawresize', expected=b'E4', resize=True)
        terminal('secret', 'sëcret\nignored'.encode(), 'sëcret'.encode())

        # A program holding the terminal puts it back however it ends: its exit bytes, then the mode.
        def held(name, signum=None):
            master, slave = pty.openpty()
            original = termios.tcgetattr(slave)
            process = subprocess.Popen([binaries[name]], stdin=slave, stdout=slave, stderr=subprocess.PIPE)
            try:
                if signum is not None:
                    deadline = time.monotonic() + 15
                    while termios.tcgetattr(slave)[3] & termios.ICANON:
                        assert process.poll() is None, process.communicate()
                        assert time.monotonic() < deadline, 'never entered raw mode'
                        time.sleep(.005)
                    process.send_signal(signum)
                _, report = process.communicate(timeout=15)
                output = b''
                while select.select([master], [], [], 0)[0]:
                    output += os.read(master, 4096)
                assert termios.tcgetattr(slave) == original, (name, signum, 'mode not restored')
                return process.returncode, output, report
            finally:
                if process.poll() is None:
                    process.kill()
                    process.wait()
                os.close(master)
                os.close(slave)

        for signum in [signal.SIGTERM, signal.SIGINT]:
            assert held('held', signum) == (-signum, b'<bye>', b''), (signum, held('held', signum))
        assert held('heldexit') == (0, b'<bye>', b''), held('heldexit')
        code, output, report = held('heldcrash')
        assert (code, output) == (1, b'<bye>') and report, (code, output, report)
        terminal('secret', expected=b'ab', chunks=[b'a', b'b', b'\r'])
        terminal('secret', expected=b'ac', chunks=[b'a', b'b', b'\x7f', b'c', b'\r'])
        terminal('secret', expected='二a'.encode(), chunks=['二'.encode(), '😀'.encode(), b'\x7f', b'a', b'\r'])
        master, slave = pty.openpty()
        try:
            original = termios.tcgetattr(slave)
            result = subprocess.run([binaries['secret']], input=b'pipe secret\n', stdout=slave, stderr=subprocess.PIPE, timeout=15)
            assert (result.returncode, result.stderr) == (0, b'pipe secret'), result
            assert termios.tcgetattr(slave) == original
        finally:
            os.close(master)
            os.close(slave)
        # Also exercise ordinary binaries without leak instrumentation.
        source = root / 'plain.dark'
        source.write_text(programs['all'])
        subprocess.run([compiler, *cache, '-q', str(source), '-o', str(root / 'plain')], check=True, timeout=300)
        result = subprocess.run([root / 'plain'], input=b'plain', capture_output=True, timeout=15)
        assert (result.returncode, result.stdout, result.stderr) == (0, b'plain', b''), result
    print('Stdin stream, UTF-16 boundaries, terminal keys, resize and secret regressions passed')


if __name__ == '__main__':
    main()
