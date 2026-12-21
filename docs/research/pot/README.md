# Proof-of-Transit (PoT) for PolKA in VixESrtr

This folder holds the technical specification and plan for the multi-dataplane PoT research initiative. PoT is added as a separate encapsulation next to PolKA. Legacy PolKA (EtherType 0x8842) stays byte-for-byte unchanged when PoT is disabled.

Three independent algorithms are in scope, each keeping its own mathematics:

- **CRC4EVER**: chained CRC-32C path consistency (first algorithm, all targets).
- **PoT-PolKA**: Shamir secret sharing with Lagrange constants, modulo a Mersenne prime.
- **PathSec**: ordered keyed chain (HalfSipHash, SipHash, HMAC-SHA256 profiles).

Targets: native Java (reference and functional forwarding), libpcap and DPDK (shared p4emu engine), XDP/eBPF, Tofino; BMv2 for preliminary P4 checks only.

## Status

| Item | State |
| --- | --- |
| M0 plan | written 2026-12-19 |
| D1 to D6 (wire signal, outputIdentifier, CRC4EVER CRC, mPolKA scope, CLI shape, baseline host) | approved 2026-12-19; D6 host is the `vixesrtr` testbed, Tofino/DPDK access holders still open |
| D11 (BMv2), D12 (governance) | decided 2026-12-19: BMv2 PolKA fixed (#25), governance applied (#3) |
| D7 to D10, D13 | open, see [implementation-plan.md](implementation-plan.md) |
| Baseline build and self-tests | in CI: `mpls-polka*` 21/21, `p4lang-rout180`..`185` over p4emu 6/6, native build; full M0 baseline still open (#2) |
| Code | no PoT code yet; BMv2 PolKA (prerequisite for P4 tests) merged in #25 |

Labels used in these documents: **Verified** (checked in source at commit 51a6284f56 or measured), **Paper**, **Reference code** (public nerds-ufes repositories), **Proposed** (needs approval), **Assumption** / **Open**.

## Documents

| File | Contents |
| --- | --- |
| [architecture.md](architecture.md) | current PolKA code paths, bypass paths, PoT roles, contracts, policy |
| [scientific-requirements.md](scientific-requirements.md) | what each paper establishes, traceability matrix, backend feasibility |
| [wire-format.md](wire-format.md) | EtherType 0x88B5 header layout and processing rules |
| [algorithms.md](algorithms.md) | CRC4EVER, Shamir and PathSec specifications |
| [control-plane.md](control-plane.md) | capability discovery, p4lang `pot*` messages, CLI, lifecycle |
| [security-model.md](security-model.md) | assumptions, properties per profile, threats, fail-closed rules |
| [testing-strategy.md](testing-strategy.md) | golden vectors, conformance, test cases, testbeds |
| [benchmark-plan.md](benchmark-plan.md) | metrics, methodology, reproducibility manifest |
| [implementation-plan.md](implementation-plan.md) | baseline, milestones M0 to M8, risks, governance proposal, decisions |
| [dataplanes/](dataplanes/) | per-backend modification maps: java, libpcap, dpdk, xdp, tofino, bmv2 |

Architecture decisions: [docs/adr/](../../adr/), ADR-0001 to ADR-0005.

## References

1. E. S. Borges et al., "PoT-PolKA: Let the Edge Control the Proof-of-Transit in Path-Aware Networks," IEEE TNSM 21(4), 2024. https://doi.org/10.1109/TNSM.2024.3389457
2. M. Martinello et al., "PathSec: Path-Aware Secure Routing with Native Path Verification and Auditability," IEEE NFV-SDN 2024. https://doi.org/10.1109/NFV-SDN61811.2024.10807493
3. E. Borges et al., "DEMO: CRC4EVER: Cyclic Redundancy Check for Enhanced Verification and Efficient Routing," ACM SIGCOMM Posters and Demos 2025. https://doi.org/10.1145/3744969.3748446
4. Reference code: https://github.com/nerds-ufes/polka, https://github.com/nerds-ufes/CRC4EVER
