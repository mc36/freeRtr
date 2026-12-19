#!/usr/bin/env python3
"""Run a test's tping lines against the Containerlab routers, as the freeRtr
tester does: 'tping <percent> <rounds> <args>' sends 'ping <args>' up to
rounds+1 times, one second apart, and passes on the first matching result.

Usage: run_tping.py <lab dir>
"""
import re, socket, subprocess, sys, time

lab = sys.argv[1]

def mgmt_ip(node):
    return subprocess.run(['docker', 'inspect', '-f', '{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}',
                           'clab-polka-e2e-' + node], capture_output=True, text=True, check=True).stdout.strip()

class Cli:
    def __init__(self, ip):
        self.s = socket.create_connection((ip, 2323), timeout=60)
        self.buf = b''
    def _read(self, until, timeout):
        end = time.time() + timeout
        self.s.settimeout(1)
        while time.time() < end:
            m = re.search(until, self.buf)
            if m:
                out, self.buf = self.buf[:m.end()], self.buf[m.end():]
                return out.decode(errors='replace')
            try:
                d = self.s.recv(4096)
            except socket.timeout:
                continue
            if not d:
                break
            self.buf += re.sub(rb'\xff[\xfb-\xfe].|\xff[^\xfb-\xfe]', b'', d)   # drop telnet negotiation
        return None
    def ping(self, args):
        self.buf = b''
        self.s.sendall(('ping %s\r\n' % args).encode())
        out = self._read(rb'result=[0-9.]+%', 60)
        if out is None:
            return -1
        return int(float(re.search(r'result=([0-9.]+)%', out).group(1)))

def connect(node):
    for _ in range(60):
        try:
            return Cli(mgmt_ip(node))
        except OSError:
            time.sleep(2)
    raise SystemExit('cannot reach the CLI of ' + node)

def ping(node, args):
    """One ping; reconnects once if the telnet session was closed."""
    for attempt in (1, 2):
        try:
            return clis[node].ping(args)
        except OSError:
            clis[node] = connect(node)
    return -1

clis, fails, total = {}, [], 0
for line in open(lab + '/tpings.txt'):
    node, rest = line.split(' ', 1)
    want, rounds, args = rest.split(' ', 2)
    args = args.strip()
    lo, _, hi = want.partition('-')
    lo, hi = int(lo), int(hi or lo)
    if node not in clis:
        clis[node] = connect(node)
    got = -1
    for _ in range(int(rounds) + 1):
        got = ping(node, args)
        if lo <= got <= hi:
            break
        time.sleep(1)
    total += 1
    ok = lo <= got <= hi
    if not ok:
        fails.append(line.strip())
    print('%-4s ping %-26s expected %-7s got %4d%%  %s' % (node, args, want + '%', got, 'PASS' if ok else 'FAIL'), flush=True)
print('RESULT: %d tpings, %d failed' % (total, len(fails)))
sys.exit(0 if not fails else 1)
