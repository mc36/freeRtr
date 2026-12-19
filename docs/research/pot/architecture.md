# PoT architecture

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests.

## Current PolKA architecture (verified)

In freeRtr, the value a node decodes from the routeID is the **next node’s index**, not a physical port. That index is the IGP segment-routing index, `segrouIdx`. Each node resolves the index to an adjacency through its routing table. Every PoT “portID/outputIdentifier” in this plan therefore means this logical next-node index unless stated otherwise.

### Data model

- **nodeID**: `ifcPolka.generatePolynomial(crcBase, count)` deterministically generates `count` pairwise-coprime GF(2) polynomials from `crcBase`. Node *i* uses `coeffs[localId]`. Configured per interface as `polka enable <localId> <crcBase> <count>` (self-tests use `65536 10`, i.e. degree-16 polynomials). Because generation is deterministic, every node can compute every other node’s nodeID locally. `src/org/freertr/ifc/ifcPolka.java:99-147`
- **routeID**: 128-bit CRT result, `encodeRouteIdUni(coeffs, ids)`. Node `ids[i]` encodes `ids[i+1]`; the last node (tail) encodes `0` = deliver locally. `ifcPolka.java:156-187`
- **Decode**: `decodeRouteIdCrc` = CRC16 (poly = nodeID, init 0, xorout 0, not reflected) over routeID bytes 0..13, XOR routeID bytes 14..15. `ifcPolka.java:239-243`
- **Header (20 bytes, EtherType 0x8842)**: byte 0 version/type (0 = unicast, non-zero = mPolKA multicast), byte 1 TTL, bytes 2-3 inner EtherType, bytes 4-19 routeID. Parsed into the **NSH fields** of `packHolder` (`NSHmdt`, `NSHttl`, `IPprt`, `NSHmdv`). `ifcPolka.java:277-302`
- **Metadata lifecycle**: `packHolder.clear()` resets and `copyFrom` deep-copies the NSH fields. `src/org/freertr/pack/packHolder.java:375-379, 451-455`. PoT state must be added here too.

### Call paths

1. **Headend (ingress edge)**: `cfgIfc` `tunnel mode polka` creates `clntPolka` (`cfgIfc.java:5008-5019`). `clntPolka.workDoer()` builds `ids[]` from `tunnel domain-name` hops plus the tunnel destination, resolving each through `segrouIdx` (`clntPolka.java:313-368`). The headend itself is not in `ids[]`. `sendPack()` sets NSH fields (`:180-195`), then `ipIfc4/6.sendPolka()` calls `createPolkaHeader` and the Ethernet header (`ipIfc4.java:271-282`, `ipIfc6.java:402-413`).
2. **Transit and tail (Java)**: `ifcPolka.recvPack()` (`ifcPolka.java:322-336`) calls `ipMpls.gotPolkaPack()` (`src/org/freertr/ip/ipMpls.java:786-900`). It decrements TTL; if `NSHmdt == 0` it decodes the next index. Index 0 means decapsulate and hand to IPv4/IPv6/MPLS (`:796-817`). Otherwise `fwd.actualIU` index → route → next hop → `sendPolka` (`:819-849`). A non-zero `NSHmdt` takes the mPolKA bitmap path (`:852-900`).
3. **PPP ingress**: PolKA also arrives over PPP (`ifcPppPolka`, PPPTYPE\_POLKA mapping in `misc/forward/p4emu_fwd.h:222-258`).
4. **Offload export**: `servP4langConn` sends `polkapoly_*` (nodeID per interface, `:3038-3053`), `polkaidx_*` (index → neighbor, `:4985-4994`), and `polroute4/6_*` (headend encap with routeID, `:5144-5150`). Counters come back as `polka_cnt`/`mpolka_cnt` (`:800-849`). The dataplane’s `capabilities` hello line is stored as a free string (`:263-265`).
5. **C engine** (`misc/forward/p4emu_fwd.h:2313-2372`): per-ingress-port CRC16 table lookup, decode, then `polkaIdx` → neighbor, or decapsulate on 0. Headend encap is route command 9 (unicast) and 10 (multicast) (`:1059-1083`). This one engine is linked into **p4pcap, p4dpdk, p4xsk, p4urng, p4raw, p4map, p4udp** (`misc/forward/c.sh`). libpcap and DPDK differ only in packet I/O.
6. **XDP** (`misc/forward/p4xdp_kern.c:944-971`, encap `:203-214`): unicast only, CRC16 table in BPF map `polpols`, index map `polidxs`. No mPolKA.
7. **Tofino** (`misc/p4bf/include/ig_ctl_polka.p4`): `CRCPolynomial<bit<16>>` with compile-time default `65539`, reprogrammed at runtime by `polkapoly` as **one global default entry** (`misc/p4bf/rare/api/polkapoly.py`). So it holds one nodeID per switch, even though Java sends it per interface. Built with `c-polka.sh` (`-DHAVE_POLKA`); tested by `cfg/p4lang311.ini`.
8. **BMv2** (`misc/p4bmv2/include/ig_ctl_polka.p4`): uses fixed `HashAlgorithm.crc16`, not the node polynomial. `cfg/p4lang1.ini` lists `-polka`, so **PolKA is excluded from BMv2 tests**. Treat BMv2 PolKA as non-functional until proven otherwise.

### Paths that could bypass mandatory PoT

| # | Path | Risk if PoT added naively | Planned control |
| --- | --- | --- | --- |
| B1 | Legacy `ipMpls.gotPolkaPack` unicast | PoT packet parsed as plain PolKA, proof ignored | Separate EtherType, so the legacy handler never sees PoT packets |
| B2 | `NSHmdt != 0` multicast branch (Java and C `bufD[bufP]!=0`) | Reusing the version byte for PoT would be read as an mPolKA bitmap and replicate wrongly | Do not reuse the version byte |
| B3 | Tofino `tbl_polka` ignores version | Forwards PoT packets as plain PolKA and strips only 20 bytes, corrupting the payload | Separate EtherType; parser default for unknown types |
| B4 | Offload export of `polroute*`/`polkaidx` | Hardware forwards without PoT while Java believes PoT is on | Capability-gated export; enforce → drop or punt, never plain encap |
| B5 | Unknown EtherType handling in C/XDP | Punted to CPU (`p4emu_fwd.h:2444`, `p4xdp_kern.c` default → `punt`) | Acceptable: Java slow path verifies; rate-limit with CoPP |
| B6 | PPP PolKA | Separate ingress mapping | Add the PoT PPP protocol number or reject PoT on PPP in M1 |
| B7 | Tail decapsulation (index 0) | Delivery without verification | Verification precedes decap in the PoT handler only |

Pre-existing issues found (not PoT-specific; report upstream separately): `ipMpls.java:853` dereferences `fwd4`/`fwd6` without the null checks used at `:822-829`. `new ifcPolka(..)` indexes `coeffs[id]` without checking `id < count`.

## PoT packet path at a glance

```
            Java control plane on every router (profiles, references, keys)
            programs its own dataplane via p4lang pot* messages
               |              |               |               |
               v              v               v               v
  +-----------------+  +--------------+  +--------------+  +------------------+
  | Headend         |->| Transit node |->| Transit n    |->| Egress (tail)    |
  | adds PolKA+PoT  |  | decode index |  | same update; |  | decode yields 0; |
  | sets PoT0/RND/  |  | update proof |  | Shamir share,|  | verify, then     |
  | seq             |  | (nodeID/key) |  | PathSec key  |  | strip; enforce   |
  +-----------------+  +--------------+  +--------------+  +------------------+
                              | deviation
                              v
            +--------------------------------------------------+
            | Legacy or misrouted node (no "polka pot"):       |
            | 0x88B5 unknown -> Java drops, C/XDP punt to CPU  |
            +--------------------------------------------------+
```

Every hop carries EtherType 0x88B5: PolKA header (20 B), PoT header (8 B), body (4 to 16 B).

Offloaded dataplanes take the same three roles through p4lang messages. A route whose dataplane lacks the PoT capability is never exported as plain PolKA.

## Unified PoT framework and contracts (proposed)

PolKA routing stays untouched. PoT is a separate layer with three roles, one algorithm interface and one profile object. Every backend implements the same logical contract; the source code is not shared.

### Roles

| Role | Where in freeRtr | Does |
| --- | --- | --- |
| Ingress edge (headend) | `clntPolka` with a PoT profile attached | builds PolKA + PoT header, sets PoT₀ / RND / nonce |
| Transit node | new PoT handler next to `ifcPolka` on each PolKA interface | decodes next index exactly as today, then updates the proof with its own nodeID and the decoded index |
| Egress verifier (tail) | the node whose decode yields 0 | looks up the profile, checks routeID binding and proof, applies policy, strips the PoT header, then decapsulates |
| Controller | each router’s Java control plane (freeRtr has no central controller); optional offline generator for secrets | computes references, generates/loads secrets, programs dataplanes |

### Logical operations

| Operation | Input | Output | Who |
| --- | --- | --- | --- |
| `capabilities()` | — | list of algorithm IDs, metadata sizes, arithmetic widths, primitives, table capacity, monitor/enforce support | every backend |
| `profileInstall(p)` / `profileRemove(id)` | profile id, epoch, algorithm, role, parameters, key refs | ok / reject with reason | controller → backend |
| `initialize(p, pkt)` | profile, packet | PoT header body | ingress |
| `update(node, out, body)` | own nodeID or key, decoded next index, body | new body | transit |
| `computeReference(p, path, fixed)` | profile, ordered `ids[]`, per-packet fixed fields (RND/nonce) | expected proof | controller (CRC4EVER, Shamir) or egress (PathSec) |
| `verify(p, pkt)` | profile, packet | PASS, FAIL, UNKNOWN\_PROFILE, MALFORMED, ROUTE\_MISMATCH, REPLAY, STALE\_EPOCH | egress |
| `counters(p)` | profile | pass, fail by reason, bytes | backend → controller |

### Java structure

This follows freeRtr’s one-package-per-prefix convention and adds mostly new files, to keep upstream merges cheap.

- `org.freertr.pot.potAlgo` (interface), with `potCrc4ever`, `potShamir`, `potPathsec`: reference arithmetic, also used to generate golden vectors.
- `potHeader`: canonical codec (parse/serialize, length checks), the only place byte offsets live in Java.
- `potProfile`, `potProfileTable`: profile id, epoch, algorithm, role, parameters, key references, policy, counters.
- `potShamirGen`: share, LPC and secret generation with exact arithmetic.
- `potVectors`: deterministic golden-vector generator, exposed as `test pot vectors <algo>`.
- `ifcPolkaPot`: ethertype handler for the new EtherType. It reuses `ifcPolka.decodeRouteId` and `ipMpls` next-hop resolution through a small refactor that extracts the index → adjacency lookup.

Edits to existing files, kept minimal: `packHolder` (PoT fields in `clear`/`copyFrom`), `clntPolka` (profile reference, PoT send path), `ipIfc`/`ipIfc4`/`ipIfc6`/`ipIfcLoop` (`sendPolkaPot`), `cfgIfc` (commands), `userShow`/`userExec` (show), `servP4langConn` (export and capability gating), `debugger` (`pot` flags).

### Policy

- `off`: no PoT header is added or accepted. Legacy behaviour.
- `monitor`: verify and count, forward regardless. Used for rollout and measurements.
- `enforce` (mandatory): drop on any non-PASS result, including unknown profile, malformed header and stale epoch. A backend that cannot enforce a profile must not be given that route.
- A packet without PoT arriving where a profile requires PoT is counted as `MISSING` and dropped in enforce mode. Applies to plain 0x8842 packets for a routeID bound to an enforce profile.
