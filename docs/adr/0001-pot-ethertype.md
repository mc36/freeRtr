# ADR-0001: Separate EtherType 0x88B5 for PolKA PoT

- Status: accepted
- Date: 2026-12-19 (decision D1)

## Context

The PolKA header is 20 bytes under EtherType 0x8842: version (8), TTL (8), inner EtherType (16), routeID (128). The version byte already distinguishes unicast (0) from mPolKA multicast (non-zero):

- Java: `ipMpls.gotPolkaPack` takes the multicast bitmap branch when `NSHmdt != 0` (`src/org/freertr/ip/ipMpls.java:795`, `:852`).
- C engine: `bufD[bufP + 0] == 0` selects unicast, anything else multicast (`misc/forward/p4emu_fwd.h:2321`).
- Tofino: `ig_ctl_polka.p4` does not check the byte and strips exactly 20 bytes.

Unknown EtherTypes are dropped by Java (no `ifcEthTyp` handler) and punted to the CPU by the C engine (`p4emu_fwd.h:2444`) and XDP (`p4xdp_kern.c` default case).

## Decision

PoT packets use EtherType **0x88B5** (IEEE 802 Local Experimental EtherType 1). The packet carries the unchanged 20-byte PolKA header with version 0, then an 8-byte PoT common header, then a fixed-size body per algorithm (see `docs/research/pot/wire-format.md`).

## Consequences

- Legacy nodes never forward a PoT packet as plain PolKA: they drop it or send it to the Java slow path.
- Punted packets are a CPU load surface; existing CoPP applies.
- 0x88B5 is for experiments. A production deployment needs an assigned EtherType (open item).
- 0x88B5 and 0x88B6 do not occur in `src/`, `misc/forward/`, `misc/p4bf/include/` or `misc/p4bmv2/include/` (verified by grep at 51a6284f56).

## Alternatives considered

- Reuse the version byte: rejected; legacy Java and C read it as an mPolKA bitmap, Tofino ignores it and corrupts the payload.
- IOAM (RFC 9197/9378) carriage: needs an IP or NSH transport PolKA does not have; may be revisited.
