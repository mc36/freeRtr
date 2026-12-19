# PoT security model and limitations

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests.

Only the keyed PathSec profiles resist a deliberate on-path forger. CRC4EVER detects non-malicious deviation; Shamir detects deviation by nodes that lack shares but not reordering or replay. Results and papers from this platform must always name the profile.

### Assumptions

- Single administrative domain (as in all three papers). Control plane and router configuration are trusted. Secrets reach nodes through a secure out-of-band channel (operator or orchestrator over SSH/NETCONF).
- The p4lang channel between Java and its dataplane is trusted (local or management network).
- Adversary: can redirect traffic (skip, add, partial or complete detour, reorder hops), modify any header field, drop, inject and replay packets, and observe traffic. May compromise individual nodes and their secrets.

### Properties by profile

| Property | crc4ever (0x01/0x02) | shamir-m31 (0x10) | pathsec keyed (0x20/0x21/0x22) | pathsec-crc32-repro (0x2F) |
| --- | --- | --- | --- | --- |
| Path consistency (right node set) | yes, against non-malicious faults | yes | yes | non-malicious only |
| Order of traversal | yes (chain), non-malicious | **no** (paper) | yes | non-malicious only |
| Resists deliberate forgery | **no**: all inputs public | yes without shares; limited by 31-bit field | yes; bound by tag length (2⁻³² or 2⁻⁶⁴) and primitive | **no** |
| Packet payload integrity | no | no | no (header only, v1) | no |
| Replay protection | no | **no** (paper) | yes, with egress window where supported | no |
| Auditability | counters | counters | counters + export hook (blockchain later) | counters |

### Threats and controls

| Threat | Control |
| --- | --- |
| Header or routeID modification | egress checks routeID == profile’s authorized routeID (ROUTE\_MISMATCH); keyed profiles bind routeID through L₀ |
| Unauthorized path or routeID | no verifier profile → UNKNOWN\_PROFILE → drop in enforce |
| Missing metadata (PoT stripped, packet re-sent as plain 0x8842) | verifier marks routeIDs of enforce profiles; plain PolKA arriving for them → MISSING, drop |
| Downgrade to a weaker profile | profile is bound to one algorithm ID and epoch; a header with another algorithm for the same profile ID is MALFORMED |
| Replay / pre-replay | keyed profiles: seq + epoch + window; other profiles: documented as unprotected |
| Offload bypass | capability-gated export; never export PoT tunnels as `polroute*`; test that removing a token stops tagging and drops in enforce |
| Legacy bypass | separate EtherType; legacy nodes drop or punt; tests send PoT packets to legacy configs |
| Punt flooding (unknown EtherType to CPU) | existing CoPP; documented as a DoS surface |
| Key compromise | per-node, per-epoch keys; rotation via epoch; a compromised node can forge its own hop and, with stolen keys, others’ (paper Sec. II-B) |
| Unauthorized configuration | out of scope (trusted control plane); secrets masked in show/log/debug, encrypted in config |
| Secrets in Git | test configs use clearly fake keys; no real experimental keys committed |

### Fail-closed rules

1. Enforce + any non-PASS result → drop and count by reason.
2. Enforce + dataplane lacks capability → route exported as drop, error logged; never plain forwarding.
3. Unknown algorithm at transit → drop.
4. Malformed or truncated → drop before any further parsing.
5. Configuration that a backend cannot honour is rejected at commit with a reason; it is never silently degraded to monitor or off.
