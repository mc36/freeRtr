# libpcap (shared p4emu engine): modification map

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests.

| File | Change |
| --- | --- |
| `p4emu_hdr.h` | `ETHERTYPE_POLKA_POT` 0x88B5; stats counters |
| `p4emu_tab.h` | tables: `potNode` (port → accepted algorithms), `potShare`, `potKey`, `potProf` (vrf, profile → verifier state, replay window); CRC-32C table init |
| `p4emu_fwd.h` near :2313 | new `case ETHERTYPE_POLKA_POT`: same TTL and CRC16 decode as PolKA, then the update or verify; encap as route command 12 next to 9/10 (:1059) |
| `p4emu_msg.h` (:425-456, :3248-3283, :3474) | parse `pot*` messages, `pot_cnt` reporting, capability tokens; SipHash/HalfSipHash in a new `p4emu_pot.h` (portable C, no dependency); HMAC via libcrypto only under `#ifndef HAVE_NOCRYPTO` |
| `p4emu_fwd.h` PPP mapping (:222-258) | no PPP mapping for 0x88B5 in v1 |
| `p4fuzzer.c`, `p4bench*` | fuzz cases for truncated PoT headers; bench files `p4bench_pot_*.txt` |

libpcap-specific: none in the I/O library (`p4pcap.c`). Diagnostics use existing capture paths plus `debug polka pot` on the Java side.
