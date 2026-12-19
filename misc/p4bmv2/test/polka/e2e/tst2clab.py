#!/usr/bin/env python3
"""Convert a freeRtr p4lang self-test (.tst) into a Containerlab lab.

Every 'addrouter' becomes a freeRtr container with the test's own
configuration; the 'addother' dataplane becomes the BMv2 node 'dp'.
Links follow the $Na$/$Nb$ tokens of the hardware lines. The test's
'tping' lines are written to tpings.txt for run_tping.py.

Usage: tst2clab.py <file.tst> <lab dir>
"""
import os, re, sys

tst, lab = sys.argv[1], sys.argv[2]
TELNET = ['server telnet tel', ' security protocol telnet', ' no exec authorization',
          ' no login authentication', ' vrf v1', ' exit']
routers, other, links, tpings = {}, None, {}, []
lines = open(tst).read().splitlines()
i = 0
while i < len(lines):
    l = lines[i]
    m = re.match(r'^(addrouter|addother) (\S+)', l)
    if m:
        kind, name = m.groups()
        i += 1
        hw = []
        while lines[i].strip() != '!':
            hw.append(lines[i]); i += 1
        i += 1
        sw = []
        while i < len(lines) and lines[i].strip() != '!':
            sw.append(lines[i]); i += 1
        ifcs = []
        for h in hw:
            hm = re.match(r'^int (eth\d+) eth (\S+) \$(\d+)([ab])\$ \$\d+[ab]\$', h)
            if not hm:
                raise SystemExit('unsupported hardware line: ' + h)
            ifc, mac, link, side = hm.groups()
            ifcs.append((ifc, mac))
            links.setdefault(link, []).append(('dp' if kind == 'addother' else name, ifc))
        if kind == 'addother':
            other = name
        else:
            routers[name] = (ifcs, sw)
        continue
    m = re.match(r'^(r\d+) tping (.+)$', l)
    if m:
        tpings.append(m.groups())
    i += 1

os.makedirs(lab, exist_ok=True)
for name, (ifcs, sw) in routers.items():
    d = os.path.join(lab, name)
    os.makedirs(d, exist_ok=True)
    hw = ['hwid clab']
    with open(os.path.join(d, 'ifaces'), 'w') as f:
        for ifc, mac in ifcs:
            n = int(ifc[3:])
            hw.append('int %s eth %s 127.0.0.1 %d 127.0.0.1 %d' % (ifc, mac, 20000 + 2 * n, 20001 + 2 * n))
            f.write('%s %d %d\n' % (ifc, 20001 + 2 * n, 20000 + 2 * n))
    hw.append('tcp2vrf 2323 v1 23')
    open(os.path.join(d, 'hw.txt'), 'w').write('\n'.join(hw) + '\n')
    open(os.path.join(d, 'sw.txt'), 'w').write('\n'.join(sw + TELNET) + '\n')

topo = ['name: polka-e2e', 'topology:', '  nodes:']
for name in routers:
    topo += ['    %s:' % name, '      kind: linux', '      image: vixesrtr/freertr-test',
             '      binds: [%s:/cfg]' % os.path.abspath(os.path.join(lab, name)),
             '      cap-add: [NET_ADMIN, NET_RAW]']
topo += ['    dp:', '      kind: linux', '      image: vixesrtr/bmv2-polka-test',
         '      cmd: sh /dp/dp-entry.sh',
         '      binds: [%s:/dp]' % os.path.abspath(os.path.join(lab, 'dp')),
         '      cap-add: [NET_ADMIN, NET_RAW]',
         '      sysctls: {net.ipv6.conf.all.disable_ipv6: 1, net.ipv6.conf.default.disable_ipv6: 1}']
topo.append('  links:')
for link, ends in sorted(links.items(), key=lambda x: int(x[0])):
    if len(ends) != 2:
        raise SystemExit('link %s has %d ends' % (link, len(ends)))
    topo.append('    - endpoints: ["%s:%s", "%s:%s"]' % (ends[0] + ends[1]))
open(os.path.join(lab, 'topo.clab.yml'), 'w').write('\n'.join(topo) + '\n')
open(os.path.join(lab, 'tpings.txt'), 'w').write(''.join('%s %s\n' % t for t in tpings))
print('%d routers, dataplane %s, %d links, %d tpings' % (len(routers), other, len(links), len(tpings)))
