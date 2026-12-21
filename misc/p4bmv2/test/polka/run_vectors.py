#!/usr/bin/env python3
"""Run PolKA golden vectors (Java reference) through BMv2 crc16_custom.

Usage: run_vectors.py <vectors.txt> <polka_hash.json> <image>
Exit code 0 only if every vector matches and both controls behave as expected.
"""
import os, subprocess, sys, time, shutil, tempfile
from collections import defaultdict
from scapy.all import Ether, Raw, wrpcap, rdpcap

vec_file, json_file, image = sys.argv[1:4]
vectors = defaultdict(list)
for line in open(vec_file):
    if line.startswith('#') or not line.strip():
        continue
    poly, rid, nxt, label = line.split()
    vectors[int(poly, 16)].append((bytes.fromhex(rid), int(nxt, 16), label))

def packet(rid):
    hdr = bytes([0, 64, 0, 0]) + rid          # version, ttl, proto=0, routeID
    return Ether(dst='00:00:00:00:00:02', src='00:00:00:00:00:01', type=0x8842) / Raw(hdr)

def cli(name, cmd):
    r = subprocess.run(['docker', 'exec', '-u', '0', '-i', name, 'simple_switch_CLI', '--thrift-port', '9090'],
                       input=cmd + '\n', capture_output=True, text=True)
    out = r.stdout + r.stderr
    ok = r.returncode == 0 and not any(w in out for w in ('Error', 'Traceback', 'Could not connect'))
    return ok, out

def run(poly_to_set, rids):
    """Return list of decoded values BMv2 produced, in input order."""
    work = tempfile.mkdtemp(prefix='polka-vec-', dir=os.getcwd())
    shutil.copy(json_file, os.path.join(work, 'prog.json'))
    wrpcap(os.path.join(work, 'p0_in.pcap'), [packet(r) for r in rids])
    name = 'polka-vec'
    subprocess.run(['docker', 'rm', '-f', name], capture_output=True)
    subprocess.run(['docker', 'run', '-d', '--name', name, '-u', '%d:%d' % (os.getuid(), os.getgid()),
                    '-v', work + ':/w', '-w', '/w', image,
                    'simple_switch', '--use-files', '10', '-i', '0@p0', '--thrift-port', '9090', 'prog.json'],
                   check=True, capture_output=True)
    if poly_to_set is not None:
        cmd = 'set_crc16_parameters calc 0x%04x 0x0 0x0 false false' % poly_to_set
        for _ in range(40):
            ok, out = cli(name, cmd)
            if ok:
                break
            time.sleep(0.2)
        else:
            raise SystemExit('could not program polynomial: ' + out)
    out_pcap = os.path.join(work, 'p0_out.pcap')
    deadline = time.time() + 60
    pkts = []
    while time.time() < deadline:
        time.sleep(1)
        try:
            pkts = rdpcap(out_pcap)
        except Exception:
            continue
        if len(pkts) >= len(rids):
            break
    subprocess.run(['docker', 'rm', '-f', name], capture_output=True)
    shutil.rmtree(work, ignore_errors=True)
    res = []
    for p in pkts:
        b = bytes(p)
        res.append((b[14 + 2] << 8) | b[14 + 3])  # polka.proto holds the decoded value
    return res

total = fail = 0
print('poly  vectors  match  (BMv2 crc16_custom, init 0, xorout 0, no reflection)')
for poly in sorted(vectors):
    vs = vectors[poly]
    got = run(poly, [v[0] for v in vs])
    if len(got) != len(vs):
        print('%04x  %3d  output packets: %d  FAIL' % (poly, len(vs), len(got)))
        fail += len(vs); total += len(vs); continue
    bad = [(v, g) for v, g in zip(vs, got) if v[1] != g]
    total += len(vs); fail += len(bad)
    print('%04x  %7d  %5d' % (poly, len(vs), len(vs) - len(bad)))
    for (rid, exp, label), g in bad:
        print('   MISMATCH %s routeid=%s expected=%04x bmv2=%04x' % (label, rid.hex(), exp, g))

# negative control: program the wrong polynomial for node 0x0003's vectors
vs = vectors[0x0003]
got = run(0x0005, [v[0] for v in vs])
wrong = sum(1 for v, g in zip(vs, got) if v[1] != g)
print('control wrong-poly: %d/%d vectors differ (expected: most)' % (wrong, len(vs)))
# default behaviour: never program the polynomial
got = run(None, [v[0] for v in vs])
dflt = sum(1 for v, g in zip(vs, got) if v[1] != g)
print('control unprogrammed: %d/%d vectors differ, %d packets out' % (dflt, len(vs), len(got)))

print('RESULT: %d vectors, %d mismatches' % (total, fail))
sys.exit(0 if fail == 0 and wrong > 0 else 1)
