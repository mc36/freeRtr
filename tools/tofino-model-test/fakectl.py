#!/usr/bin/env python3
###############################################################################
#
# Copyright 2026-present VixESrtr contributors
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
###############################################################################
#
# Stands in for freeRtr: replays recorded p4lang commands to bf_forwarder.py,
# injects PolKA and M-PolKA packets on the model ports and checks where they
# come out and what the polka_cnt / mpolka_cnt reports say.
# Only the standard library, so it runs in the open-p4studio image as is.
import os, socket, struct, sys, threading, time

CMDS, PORTS = sys.argv[1], sys.argv[2:]          # ports: veth peers of device ports 1..4
R1 = bytes.fromhex("007d5b4b7b2d")              # r1 mac on port 1, from polka-cmds.txt
R3 = bytes.fromhex("000000003333")
NEI = {2: bytes.fromhex("000000004444"), 3: bytes.fromhex("000000005555"), 4: bytes.fromhex("000000006666")}
POLKA = bytes.fromhex("0000000000000000000000005b6e5b6b")    # r3 -> r1 -> r5, node 1 remainder 5
MPOLKA = bytes.fromhex("000000000000000000009b6e5b51c032")   # node 1 remainder 13: local, r4, r5
NPOLKA, NMPOLKA = 100, 50

def ipv4(src, dst, size):
    hdr = struct.pack("!BBHHHBBH4s4s", 0x45, 0, 20 + 8 + size, 0, 0, 64, 1, 0, socket.inet_aton(src), socket.inet_aton(dst))
    s = sum(struct.unpack("!10H", hdr))
    s = (s >> 16) + (s & 0xffff)
    hdr = hdr[:10] + struct.pack("!H", ~(s + (s >> 16)) & 0xffff) + hdr[12:]
    return hdr + bytes([8, 0, 0, 0, 0, 0, 0, 0]) + bytes(size)

def frame(ver, routeid, inner):
    return R1 + R3 + b"\x88\x42" + bytes([ver, 255]) + b"\x08\x00" + routeid + inner

lines = []
def reader(f):
    for l in f:
        lines.append(l.strip())
        print("dp:", l.strip(), flush=True)

srv = socket.socket()
srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
srv.bind(("127.0.0.1", 9080))
srv.listen(1)
con, _ = srv.accept()
threading.Thread(target=reader, args=(con.makefile("r"),), daemon=True).start()
time.sleep(5)
w = con.makefile("w")
# the recording uses ports 1..4, tofino2-model has the cpu on 2: move them
PMAP = dict(zip("1234", os.environ.get("DEV_PORTS", "1 2 3 4").split()))
PORTARG = {"ports_add": [1], "mtu": [1], "portvrf_add": [1], "mplsttl4_add": [1], "mplsttl6_add": [1],
           "mplspack_add": [1], "polkapoly_add": [1], "mpolkapoly_add": [1], "nhop2port_add": [2, 3],
           "neigh4_add": [6], "neigh6_add": [6], "myaddr4_add": [2], "myaddr6_add": [2]}
for c in open(CMDS):
    t = c.split()
    for i in PORTARG.get(t[0], []):
        t[i] = PMAP.get(t[i], t[i])
    w.write(" ".join(t) + "\r\n")
w.flush()
def keepalive():
    while True:
        w.write("keepalive\r\n")
        w.flush()
        time.sleep(5)
threading.Thread(target=keepalive, daemon=True).start()
time.sleep(20)

socks = {}
for i, name in enumerate(PORTS, 1):
    s = socket.socket(socket.AF_PACKET, socket.SOCK_RAW, socket.htons(3))
    s.bind((name, 0))
    socks[i] = s
got = {i: [] for i in socks}
def sniff(i):
    socks[i].settimeout(1)
    end = time.time() + 30
    while time.time() < end:
        try:
            p = socks[i].recv(4096)
        except socket.timeout:
            continue
        if p[12:14] == b"\x88\x42":
            got[i].append(p)
ths = [threading.Thread(target=sniff, args=(i,)) for i in socks if i != 1]
for t in ths:
    t.start()
for n in range(NPOLKA):
    socks[1].send(frame(0, POLKA, ipv4("1.1.20.1", "1.1.20.2", 64)))
for n in range(NMPOLKA):
    socks[1].send(frame(1, MPOLKA, ipv4("2.2.2.103", "3.3.3.1", 64)))
for t in ths:
    t.join()

fails = 0
def check(ok, what):
    global fails
    print(("PASS " if ok else "FAIL ") + what, flush=True)
    fails += not ok

def kind(p, ver):
    return [q for q in p if q[14] == ver]
check(len(kind(got[3], 0)) == NPOLKA, "polka: %d of %d on port 3 (r5)" % (len(kind(got[3], 0)), NPOLKA))
check(all(q[:6] == NEI[3] and q[15] == 254 and q[18:34] == POLKA for q in kind(got[3], 0)), "polka: r5 mac, ttl 254, routeid kept")
check(not kind(got[2], 0) and not kind(got[4], 0), "polka: nothing on ports 2 and 4")
for i in (2, 3):
    m = kind(got[i], 1)
    check(len(m) == NMPOLKA, "mpolka: %d of %d copies on port %d" % (len(m), NMPOLKA, i))
    check(all(q[:6] == NEI[i] and q[15] == 254 and q[18:34] == MPOLKA for q in m), "mpolka: port %d mac, ttl 254, routeid kept" % i)
check(not kind(got[4], 1), "mpolka: nothing on port 4 (r6, bit not set)")
for i in (2, 3, 4):
    for q in got[i][:1] + kind(got[i], 1)[:1]:
        print("port %d sample: %s" % (i, q[:40].hex()), flush=True)

print("waiting for the counter reports", flush=True)
time.sleep(65)
def counter(name, idx):
    v = [l.split() for l in lines if l.startswith(name + " 1 %d " % idx)]
    return int(v[-1][3]) if v else -1
check(counter("polka_cnt", 5) == NPOLKA, "polka_cnt index 5 = %d" % counter("polka_cnt", 5))
for idx in (4, 5):
    check(counter("mpolka_cnt", idx) == NMPOLKA, "mpolka_cnt index %d = %d" % (idx, counter("mpolka_cnt", idx)))
check(counter("mpolka_cnt", 6) in (0, -1), "mpolka_cnt index 6 = %d" % counter("mpolka_cnt", 6))
print("RESULT %s, %d failed" % ("ok" if fails == 0 else "FAILED", fails), flush=True)
sys.exit(fails != 0)
