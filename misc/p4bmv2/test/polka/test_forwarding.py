#!/usr/bin/env python3
"""PolKA functional test on BMv2 with the full router.p4 (phase F1).

Runs inside the test container (see run_forwarding.sh): starts
simple_switch_grpc on veth ports 1, 2 and 64 (CPU), the real
forwarder.py --polka, and a scripted control plane that sends freeRtr's
p4lang messages. Packets are sent and captured with scapy.
"""
import os, socket, subprocess, sys, time
from scapy.all import Ether, IP, IPv6, UDP, Raw, sendp, AsyncSniffer, conf
conf.verb = 0

VECTORS = sys.argv[1] if len(sys.argv) > 1 else 'polka_vectors.txt'
results = []
R1, R2 = '00:00:00:00:01:01', '00:00:00:00:02:01'      # router MACs on ports 1, 2
N1, N2 = '00:00:00:00:01:02', '00:00:00:00:02:02'      # neighbours on ports 1, 2

def sh(cmd):
    subprocess.run(cmd, shell=True, check=True)

def crc16(poly, data):
    crc = 0
    for b in data:
        crc ^= b << 8
        for _ in range(8):
            crc = ((crc << 1) ^ poly) if crc & 0x8000 else (crc << 1)
            crc &= 0xffff
    return crc

def decode(poly, rid):
    return crc16(poly, rid[:14]) ^ int.from_bytes(rid[14:16], 'big')

def check(name, ok, detail=''):
    results.append(ok)
    print('%-62s %s %s' % (name, 'PASS' if ok else 'FAIL', detail))

# --- vectors: pick routeIDs per node polynomial, and self-check the Python decode
vec = {}
for line in open(VECTORS):
    if line.startswith('#'):
        continue
    poly, rid, nxt, label = line.split()
    rid = bytes.fromhex(rid)
    assert decode(int(poly, 16), rid) == int(nxt, 16), 'python decode disagrees with vector ' + label
    vec.setdefault(int(poly, 16), []).append((rid, int(nxt, 16), label))
def pick(poly, want_zero):
    for rid, nxt, label in vec[poly]:
        if (nxt == 0) == want_zero and label.startswith('forced-0000' if want_zero else 'random'):
            return rid, nxt
    raise SystemExit('no vector')
RID3, IDX3 = pick(0x0003, False)        # transit at node 0x0003
EGR3, _ = pick(0x0003, True)            # decodes to 0 at node 0x0003
RID5, IDX5 = pick(0x0005, False)        # transit at node 0x0005
HEAD_RID = bytes.fromhex('00000000000000000000800380040005')

# --- network: veth pairs; the switch owns vethN, the test owns vethNp
for p in ('1', '2', 'cpu'):
    sh('ip link add veth%s type veth peer name veth%sp' % (p, p))
    for i in ('veth' + p, 'veth%sp' % p):
        open('/proc/sys/net/ipv6/conf/%s/disable_ipv6' % i, 'w').write('1')
        sh('ip link set %s up' % i)
sw = subprocess.Popen('simple_switch_grpc -i 1@veth1 -i 2@veth2 -i 64@vethcpu --thrift-port 9090 --no-p4 '
                      '-- --grpc-server-addr 127.0.0.1:9559 > /w/switch.log 2>&1', shell=True)
srv = socket.socket(); srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
srv.bind(('127.0.0.1', 9080)); srv.listen(1)
time.sleep(3)
fw = subprocess.Popen('cd /w && /root/p4-python-venv/bin/python -u forwarder.py --polka '
                      '--freerouter_address 127.0.0.1 --freerouter_port 9080 > /w/forwarder.log 2>&1', shell=True)
srv.settimeout(60)
conn, _ = srv.accept()
f = conn.makefile('rw')
while f.readline().strip() != 'nomore':
    pass
time.sleep(4)

def send_cp(*lines):
    for l in lines:
        f.write(l + '\r\n')
    f.flush()
    time.sleep(2)

def exchange(pkt, wait=1.5):
    """Send on port 1, return packets seen on ports 2 and CPU."""
    s2 = AsyncSniffer(iface='veth2p'); sc = AsyncSniffer(iface='vethcpup')
    s2.start(); sc.start(); time.sleep(0.5)
    sendp(pkt, iface='veth1p')
    time.sleep(wait)
    return s2.stop(), sc.stop()

def polka(rid, ttl, proto, inner):
    hdr = bytes([0, ttl]) + proto.to_bytes(2, 'big') + rid
    return Ether(dst=R1, src=N1, type=0x8842) / Raw(hdr) / inner

def parse_polka(p):
    b = bytes(p)
    if int.from_bytes(b[12:14], 'big') != 0x8842:
        return None
    return dict(dst=b[0:6].hex(':'), src=b[6:12].hex(':'), ver=b[14], ttl=b[15],
                proto=int.from_bytes(b[16:18], 'big'), rid=b[18:34], inner=b[34:])

payload = UDP(sport=1111, dport=2222) / Raw(b'polka-f1')

# --- base configuration, as freeRtr sends it
send_cp('portvrf_add 1 1', 'portvrf_add 2 1',
        'neigh4_add 4100 10.0.2.2 %s 1 %s 2' % (N2, R2), 'nhop2port_add 4100 2 2',
        'neigh4_add 4101 10.0.1.2 %s 1 %s 1' % (N1, R1), 'nhop2port_add 4101 1 1')

print('== headend encapsulation')
send_cp('polroute4_add 10.9.9.0/24 4100 10.0.2.2 1 ' + HEAD_RID.hex(),
        'polroute6_add 2001:db8:9::/48 4100 fe80::2 1 ' + HEAD_RID.hex())
for fam, inner, ttlf in (('IPv4', IP(src='10.0.1.2', dst='10.9.9.9', ttl=64), 'ttl'),
                         ('IPv6', IPv6(src='2001:db8:1::2', dst='2001:db8:9::9', hlim=64), 'hlim')):
    out, cpu = exchange(Ether(dst=R1, src=N1) / inner / payload)
    pk = [parse_polka(p) for p in out if parse_polka(p)]
    ok = len(pk) == 1
    d = pk[0] if ok else {}
    check('headend %s: one PolKA packet on port 2' % fam, ok, 'seen=%d cpu=%d' % (len(out), len(cpu)))
    if ok:
        innerp = (IP if fam == 'IPv4' else IPv6)(d['inner'])
        check('headend %s: routeID, version 0, proto' % fam,
              d['rid'] == HEAD_RID and d['ver'] == 0 and d['proto'] == (0x0800 if fam == 'IPv4' else 0x86dd))
        check('headend %s: PolKA TTL 63, inner TTL kept at 64' % fam, d['ttl'] == 63 and getattr(innerp, ttlf) == 64,
              'polka=%d inner=%d' % (d['ttl'], getattr(innerp, ttlf)))
        check('headend %s: MACs rewritten for neighbour on port 2' % fam, d['dst'] == N2 and d['src'] == R2)

print('== transit')
inner4 = IP(src='10.0.1.2', dst='10.7.7.7', ttl=50) / payload
send_cp('polkaidx_add %d 1 4100' % IDX3)
out, cpu = exchange(polka(RID3, 40, 0x0800, inner4))
check('transit before polynomial: not forwarded (fail closed)', not any(parse_polka(p) for p in out),
      'seen=%d cpu=%d' % (len(out), len(cpu)))
send_cp('polkapoly_add 1 %d' % (0x10003))
out, cpu = exchange(polka(RID3, 40, 0x0800, inner4))
pk = [parse_polka(p) for p in out if parse_polka(p)]
check('transit at node 0x0003, index %d: forwarded on port 2' % IDX3, len(pk) == 1, 'seen=%d cpu=%d' % (len(out), len(cpu)))
if pk:
    d = pk[0]
    check('transit: PolKA TTL 39, routeID and inner TTL unchanged',
          d['ttl'] == 39 and d['rid'] == RID3 and IP(d['inner']).ttl == 50, 'polka=%d inner=%d' % (d['ttl'], IP(d['inner']).ttl))
    check('transit: MACs rewritten', d['dst'] == N2 and d['src'] == R2)
other = next(r for r, n, l in vec[0x0003] if n not in (IDX3, 0))
out, cpu = exchange(polka(other, 40, 0x0800, inner4))
check('transit, index without entry: not forwarded on port 2', not any(parse_polka(p) for p in out),
      'seen=%d cpu=%d' % (len(out), len(cpu)))
out, cpu = exchange(polka(RID3, 1, 0x0800, inner4))
check('transit, PolKA TTL 1: not forwarded on port 2', not any(parse_polka(p) for p in out),
      'seen=%d cpu=%d' % (len(out), len(cpu)))

print('== egress decapsulation')
send_cp('polkaown_add 0 1', 'route4_add 10.8.8.0/24 4100 10.0.2.2 1', 'route6_add 2001:db8:8::/48 4100 fe80::2 1')
for fam, inner, proto, ttlf in (('IPv4', IP(src='10.0.1.2', dst='10.8.8.8', ttl=30), 0x0800, 'ttl'),
                                ('IPv6', IPv6(src='2001:db8:1::2', dst='2001:db8:8::8', hlim=30), 0x86dd, 'hlim')):
    out, cpu = exchange(polka(EGR3, 40, proto, inner / payload))
    plain = [p for p in out if int.from_bytes(bytes(p)[12:14], 'big') == proto]
    check('egress %s: PolKA removed, routed out port 2' % fam, len(plain) == 1 and not any(parse_polka(p) for p in out),
          'seen=%d cpu=%d' % (len(out), len(cpu)))
    if plain:
        ip = plain[0][IP] if fam == 'IPv4' else plain[0][IPv6]
        check('egress %s: inner TTL 29 (routed hop), MACs rewritten' % fam,
              getattr(ip, ttlf) == 29 and plain[0].dst == N2 and plain[0].src == R2, 'inner=%d' % getattr(ip, ttlf))

print('== dynamic polynomial change 0x0003 -> 0x0005')
send_cp('polkaidx_add %d 1 4100' % IDX5, 'polkapoly_mod 1 %d' % (0x10005))
out, cpu = exchange(polka(RID5, 40, 0x0800, inner4))
check('node 0x0005, index %d: forwarded on port 2' % IDX5, len([p for p in out if parse_polka(p)]) == 1,
      'seen=%d cpu=%d' % (len(out), len(cpu)))
new = decode(0x0005, RID3)
expect = new in (IDX3, IDX5)                # entries that exist and point to port 2
out, cpu = exchange(polka(RID3, 40, 0x0800, inner4))
fwd = any(parse_polka(p) for p in out)
check('old 0x0003 routeID now decodes to %d: forwarded=%s as expected' % (new, expect), fwd == expect)

conn.close(); fw.terminate(); sw.terminate()
log = open('/w/forwarder.log').read()
if 'Traceback' in log:
    print(log[log.index('Traceback'):][:2000]); results.append(False)
print('RESULT: %d checks, %d failed' % (len(results), results.count(False)))
sys.exit(0 if all(results) else 1)
