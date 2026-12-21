# PoT wire format

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests. Wire signal approved as D1 (ADR-0001).

PoT packets use a new EtherType, **0x88B5** (IEEE 802 Local Experimental EtherType 1). The packet carries the unchanged 20-byte PolKA header, then an 8-byte PoT common header, then a fixed-size body per algorithm. Overhead over plain PolKA is 16 to 24 bytes, independent of path length.

### Why a new EtherType rather than the version byte

- The version byte already means unicast (0) vs mPolKA (non-zero) in Java (`ipMpls.java:795`), C (`p4emu_fwd.h:2321`) and the encap commands. Any new value is read as a multicast bitmap by legacy nodes (bypass B2).
- Tofino ignores the byte and would strip only 20 bytes (B3).
- An unknown EtherType is dropped by legacy Java (no `ifcEthTyp` handler) and punted to the CPU by C and XDP (`p4emu_fwd.h:2444`, `p4xdp_kern.c` default case). Either way the packet never becomes unverified forwarding.
- 0x88B5 and 0x88B6 do not appear anywhere in `src/`, `misc/forward/`, `misc/p4bf/include/` or `misc/p4bmv2/include/` (verified by grep). They are for experiments only; an IEEE-assigned EtherType is an open item before any production use.
- Considered and not chosen for M1: IOAM (RFC 9197/9378) carriage. It needs an IP or NSH transport that PolKA does not have; whether RFC 9197 still defines a PoT option type must be verified before revisiting.

### Layout (network byte order, offsets from the end of the Ethernet header)

| Offset | Bits | Field | Mutability | Rule |
| --- | --- | --- | --- | --- |
| 0 | 8 | PolKA version | immutable | must be 0 (unicast); else MALFORMED |
| 1 | 8 | TTL | per hop, −1 | as PolKA; excluded from every proof |
| 2 | 16 | inner EtherType | immutable | as PolKA |
| 4 | 128 | routeID | immutable | as PolKA; must equal the profile’s authorized routeID at egress |
| 20 | 4 | PoT version | immutable | = 1 |
| 20 | 4 | flags | immutable | all zero in v1; non-zero → MALFORMED (reserved for sampling/probe flags) |
| 21 | 8 | algorithm ID | immutable | table in the feasibility section |
| 22 | 8 | body length (bytes) | immutable | must equal the algorithm’s constant |
| 23 | 8 | epoch | immutable | profile key/parameter generation, for rotation |
| 24 | 32 | profile ID | immutable | egress lookup key; never 0 |
| 28 | var | body | per algorithm | below |

| Algorithm | Body fields | Body bytes | Total header | Extra vs PolKA |
| --- | --- | --- | --- | --- |
| 0x01 crc4ever-crc32c | proof (32, mutable) | 4 | 32 | +12 |
| 0x10 shamir-m31 | RND (32, immutable, < M), CML (32, mutable, < M) | 8 | 36 | +16 |
| 0x20 pathsec-hsip24-t32 | sequence (64, immutable), tag (32, mutable) | 12 | 40 | +20 |
| 0x21 / 0x22 pathsec-sip24-t64 / hmac256-t64 | sequence (64), tag (64, mutable) | 16 | 44 | +24 |
| 0x2F pathsec-crc32-repro | timestamp (32, immutable), L (32, mutable) | 8 | 36 | +16 |

### Processing rules common to every backend

1. Length check before any read: `available ≥ 28` and then `available ≥ 28 + bodyLen`. Short → drop, counter `MALFORMED`.
2. Transit nodes do not need the profile. They update using their own nodeID/key and the decoded index. This keeps CRC4EVER and PathSec table-free at transit (R-CRC-3). Shamir transit nodes do need the profile (R-SH-5).
3. Transit nodes never strip or re-create the header. Only the TTL and the mutable body fields change.
4. Egress verifies **before** decapsulation, then removes 20 + 8 + bodyLen bytes.
5. Unsupported algorithm ID at transit → drop (`UNSUPPORTED`), never forward unchanged. A node that forwards without updating would make the proof fail at egress anyway, but dropping early is clearer.
6. Java packet copies (`copyBytes`, multicast) must deep-copy PoT fields; tested explicitly.
7. MTU: `clntPolka.getMTUsize()` and the C/XDP/Tofino encap paths must subtract the full header length. Tests cover a payload at exactly MTU.
8. PoT over PPP is rejected in configuration until a PPP protocol number is chosen (B6).
