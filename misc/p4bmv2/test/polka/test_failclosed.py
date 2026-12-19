#!/usr/bin/env python3
"""Fail-closed test for PolKA on BMv2: real simple_switch_grpc + forwarder.py,
fake freeRtr control plane. Counts tbl_polka entries after each step.

Usage: test_failclosed.py <repo>/misc/p4bmv2 <image>
"""
import os, shutil, socket, subprocess, sys, time

src, image = sys.argv[1], sys.argv[2]
work = None
TABLE = 'ig_ctl.ig_ctl_polka.tbl_polka'
results = []

def prepare(tag):
    global work
    # one directory per scenario: the container runs as root and leaves root-owned files
    work = os.path.join(os.getcwd(), 'polka-fw-runs', '%s-%d' % (tag, int(time.time())))
    os.makedirs(work)
    for f in ('forwarder.py', 'router.json', 'router.txtpb'):
        shutil.copy(os.path.join(src, f), work)
    shutil.copytree(os.path.join(src, 'p4runtime_lib'), os.path.join(work, 'p4runtime_lib'),
                    ignore=shutil.ignore_patterns('__pycache__'))

def count():
    r = subprocess.run(['docker', 'exec', '-u', '0', '-i', 'polka-fw', 'simple_switch_CLI', '--thrift-port', '9090'],
                       input='table_num_entries %s\n' % TABLE, capture_output=True, text=True)
    for tok in r.stdout.replace('RuntimeCmd:', ' ').split():
        if tok.isdigit():
            return int(tok)
    raise SystemExit('cannot read table size: ' + r.stdout + r.stderr)

def check(name, got, want):
    ok = got == want
    results.append(ok)
    print('%-58s entries=%s expected=%s %s' % (name, got, want, 'PASS' if ok else 'FAIL'))

def scenario(title, fw_args, steps, stub=False):
    print('== ' + title)
    prepare(title[0])
    pre = ''
    if stub:
        os.makedirs(os.path.join(work, 'bin'))
        st = os.path.join(work, 'bin', 'simple_switch_CLI')
        open(st, 'w').write('#!/bin/sh\ncat >/dev/null\necho "Obtaining JSON from switch..."\necho Done\necho "RuntimeCmd: Error: Invalid crc16_custom name (calc)"\nexit 0\n')
        os.chmod(st, 0o755)
        pre = 'PATH=/w/bin:$PATH '
    srv = socket.socket(); srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind(('127.0.0.1', 9080)); srv.listen(1)
    subprocess.run(['docker', 'rm', '-f', 'polka-fw'], capture_output=True)
    cmd = ('simple_switch_grpc --thrift-port 9090 --no-p4 -- --grpc-server-addr 127.0.0.1:9559 '
           '> /w/switch.log 2>&1 & sleep 3; cd /w && ' + pre + '/root/p4-python-venv/bin/python -u forwarder.py '
           '--freerouter_address 127.0.0.1 --freerouter_port 9080 ' + fw_args + ' > /w/forwarder.log 2>&1')
    subprocess.run(['docker', 'run', '-d', '--name', 'polka-fw', '--network', 'host', '-u', '0',
                    '-v', work + ':/w', image, 'sh', '-c', cmd], check=True, capture_output=True)
    srv.settimeout(60)
    conn, _ = srv.accept()
    f = conn.makefile('rw')
    hello = []
    while True:
        line = f.readline().strip()
        hello.append(line)
        if line == 'nomore':
            break
    caps = [l for l in hello if l.startswith('capabilities')][0].split()
    time.sleep(4)  # pipeline config push
    for item in steps:
        if item[0] == 'caps':
            check('capability polka advertised = %s' % item[1], 'polka' in caps, item[1])
            continue
        name, lines, want = item
        for l in lines:
            f.write(l + '\r\n')
        f.flush()
        time.sleep(3)
        check(name, count(), want)
    conn.close(); srv.close()
    time.sleep(1)
    subprocess.run(['docker', 'rm', '-f', 'polka-fw'], capture_output=True)
    log = open(os.path.join(work, 'forwarder.log')).read()
    for l in log.splitlines():
        if l.startswith('polkapoly:') or l.startswith('polka:'):
            print('   log: ' + l[:150])
    if 'Traceback' in log:
        print('   forwarder traceback:\n' + log[log.index('Traceback'):][:1500])
        results.append(False)

scenario('A: normal lifecycle', '--polka', [
    ('caps', True),
    ('A1 entries before any polynomial (must stay uninstalled)', ['polkaidx_add 5 1 100', 'polkaown_add 0 1'], 0),
    ('A2 polynomial 65539 on ifc 1', ['polkapoly_add 1 65539'], 2),
    ('A3 same polynomial on ifc 3 (no conflict)', ['polkapoly_add 3 65539'], 2),
    ('A4 conflicting polynomial 65541 on ifc 2', ['polkapoly_add 2 65541'], 0),
    ('A5 conflict removed', ['polkapoly_del 2 -1'], 2),
    ('A6 entry deleted', ['polkaidx_del 5 1 0'], 1),
    ('A7 polynomial deleted on all ifcs', ['polkapoly_del 1 -1', 'polkapoly_del 3 -1'], 0),
])
scenario('B: programming fails (wrong thrift port)', '--polka --thrift_port 9999', [
    ('caps', True),
    ('B1 entries + polynomial, CLI cannot reach switch', ['polkaidx_add 5 1 100', 'polkaown_add 0 1', 'polkapoly_add 1 65539'], 0),
])
scenario('C: experimental option off', '', [
    ('caps', False),
    ('C1 PolKA messages ignored', ['polkaidx_add 5 1 100', 'polkaown_add 0 1', 'polkapoly_add 1 65539'], 0),
])
scenario('D: CLI rejects the command but exits 0', '--polka', [
    ('D1 entries + polynomial, CLI prints Error with exit 0', ['polkaidx_add 5 1 100', 'polkaown_add 0 1', 'polkapoly_add 1 65539'], 0),
], stub=True)
print('RESULT: %d checks, %d failed' % (len(results), results.count(False)))
sys.exit(0 if all(results) else 1)
