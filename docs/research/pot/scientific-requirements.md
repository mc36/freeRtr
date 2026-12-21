# Scientific requirements and feasibility

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests.

## Scientific requirements and traceability

The three papers fix the per-hop equations but not the bit-level encodings. Byte order, CRC32 parameters, field widths, modulus and replay handling are new specification decisions, marked **Proposed** below. The public reference code does not settle them either.

### What each source establishes

| Source | Published mechanism | Security claim in the paper | Stated limitation | Not specified |
| --- | --- | --- | --- | --- |
| CRC4EVER (SIGCOMM’25 demo) | PolKA forwarding by CRC modulo; Eq. 1: PoTᵢ = CRC(nodeIDᵢ ‖ portIDᵢ ‖ PoTᵢ₋₁); edge inserts PoT metadata and routeID, egress verifies and removes; Tofino PoC with CRC8 forwarding, CRC32 PoT, recirculation between two pipelines | Path verifiability from the unique routeID ↔ nodeID set mapping; table-free, line rate | Security analysis left to future work | CRC32 parameters, field widths, PoT₀, reference source at egress |
| CRC4EVER reference code (nerds-ufes/CRC4EVER `p4src/p7_polka.p4`) | EtherType 0x9966, 160-bit routeID, 48-bit `pot` field; CRC8 forwarding only | — | **No CRC32 PoT update and no egress check in the P4**; PoT set by tables only | Same as above |
| PoT-PolKA (IEEE TNSM 2024) | Shamir SSS; Poly1 secret (edge), Poly2 per-packet with RND as constant term; LPC per node; Eq. 2: CML = (CML + (Poly1(x)+Poly2(x))·LPC) mod M; Eq. 3: VERIFY = (S+RND) mod M; Mersenne reduction (Alg. 1); routeID-keyed `pot_param` table at core nodes | Information-theoretic sharing; detects skipping, addition, partial/complete detour; no forgery of CML | **Does not verify order**; **no replay/pre-replay protection**; compromised node breaks guarantees | Production modulus and widths (paper example M=31, B=5) |
| PoT-PolKA reference code (nerds-ufes/polka `mininet/pot-polka-example`) | EtherType 0x1234, 160-bit routeID, **16-bit** rnd and cml; `calc_cml` uses Mersenne fold; params from `pot_param` keyed by 4 bits of the decoded port | — | Egress check **commented out** (compares against constants 45/55); RND is a table constant, not per packet | Modulus value |
| PathSec (NFV-SDN 2024) | Eq. 2: Lᵢ = H(sᵢ(t) ‖ oᵢ(t) ‖ Lᵢ₋₁); L₀ = per-probe timestamp from ingress; probe-based (per-flow sampling) verification; blockchain smart contract stores reference and logs results | Ordered verification (hash non-commutativity); timestamp hinders precomputation | **Prototype uses CRC32, not a cryptographic hash**; proposes HalfSipHash on Tofino as future work | Key handling: Eq. 2 is unkeyed as printed, despite the HMAC wording |

### Traceability matrix

IDs are referenced by issues and test cases. Target data planes: J = Java, P = libpcap (p4emu), D = DPDK, X = XDP, T = Tofino, B = BMv2 (preliminary only).

| Req | Paper → section/equation | Requirement | Component | Test case | Targets |
| --- | --- | --- | --- | --- | --- |
| R-PLK-1 | PolKA (all three) → routeID CRT, Eq. 1 | routeID carried unchanged; decode = CRC16 mod nodeID | existing `ifcPolka` | existing `mpls-polka*`, `p4lang-rout18x` | J P D X T |
| R-CRC-1 | CRC4EVER → Eq. 1 | per-hop PoTᵢ = CRC32(nodeID ‖ out ‖ PoTᵢ₋₁) | `potCrc4ever` + C/eBPF/P4 ports | GV-CRC-\* golden vectors | J P D X T |
| R-CRC-2 | CRC4EVER → Fig. 1 “insert”, “verify & remove” | ingress inserts PoT₀, egress verifies then strips | PoT encap/decap | TC-CRC-E2E | J P D X T |
| R-CRC-3 | CRC4EVER → “table-free” | no per-path state at transit nodes | design constraint | resource review | all |
| R-SH-1 | PoT-PolKA → Step 1 | controller generates Poly1, Poly2, xᵢ, LPCᵢ, S | `potShamirGen` (Java) | GV-SH-paper (M=31 example) | J |
| R-SH-2 | PoT-PolKA → Eq. 2 | CML update mod M | core update | GV-SH-\* | J P D X T |
| R-SH-3 | PoT-PolKA → Eq. 3 | egress VERIFY = (S+RND) mod M | egress verifier | TC-SH-E2E | J P D X T |
| R-SH-4 | PoT-PolKA → Alg. 1 | Mersenne reduction with bounded widths | arithmetic lib | overflow tests | P D X T |
| R-SH-5 | PoT-PolKA → Step 2 | routeID-keyed parameter table at core nodes | profile table | TC-SH-unknown-route | all |
| R-SH-6 | PoT-PolKA → Sec. II-B, III-A limits | document no ordering, no replay protection | security model | TC-SH-reorder (expected undetected) | doc |
| R-PS-1 | PathSec → Eq. 2 | ordered chain over (nodeID, out, Lᵢ₋₁) | `potPathsec` | GV-PS-\* | J P D X T |
| R-PS-2 | PathSec → Sec. III-C timestamp | per-packet freshness input L₀ | nonce/seq field | TC-PS-replay | J P D (X T partial) |
| R-PS-3 | PathSec → Sec. VII | keyed cryptographic primitive, not CRC32 | profile set | crypto KATs | per profile |
| R-PS-4 | PathSec → Sec. III-A, D | blockchain audit | out of initial data-plane scope | — | none (later) |
| R-PS-5 | PathSec → Sec. III-A probing | optional sampling: verify every Nth packet | policy | TC-PS-sampling | J P D |
| R-COM-1 | prompt §6 | fixed-size metadata per algorithm, legacy-safe signalling | wire format | TC-WF-\* | all |
| R-COM-2 | prompt §12 | mandatory PoT fails closed | policy engine | TC-SEC-bypass | all |

## Backend capability and feasibility

CRC4EVER is expected to be feasible on all five targets. Shamir needs a per-packet modular multiply that Tofino lacks. PathSec’s security depends on which keyed primitive a target can run. These are engineering predictions, not measurements; each row closes only with compiler or test evidence.

Legend: **F** feasible, standard techniques; **C** feasible with a stated constraint; **S** study needed before commitment; **X** infeasible expected, with evidence to be produced; **—** not applicable.

| Profile (proposed ID) | Java | libpcap (p4emu) | DPDK (p4emu) | XDP/eBPF | Tofino | BMv2 |
| --- | --- | --- | --- | --- | --- | --- |
| 0x01 crc4ever-crc32c | F: `java.util.zip.CRC32C` | F: table or HW CRC32C | F: same engine; `rte_hash_crc` optional | F: table in BPF map, bounded 10-byte loop | C: `CRCPolynomial<bit<32>>` hash dependent on the PolKA hash result; stage fit to confirm with `bf-p4c` | C: needs `crc16_custom`/`crc32_custom`; PolKA itself must be fixed first |
| 0x10 shamir-m31 | F: exact `long`/`BigInteger` | F: u64, Mersenne fold | F | F: u64 multiply allowed | **S**: no runtime×runtime multiplier; per-packet RND·LPCᵢ needs nibble tables or redesign | C: bit<64> multiply |
| 0x20 pathsec-hsip24-t32 (HalfSipHash-2-4, 64-bit key, 32-bit tag) | F | F | F | F: 32-bit ARX, fixed rounds | **C**: shown on Tofino by Yoo & Chen (SPIN’21) with recirculation; cost to measure | F (slow) |
| 0x21 pathsec-sip24-t64 (SipHash-2-4, 128-bit key, 64-bit tag) | F | F | F | F: 64-bit ARX | **S**: 64-bit rotations on 32-bit ALUs; expect many passes | F (slow) |
| 0x22 pathsec-hmac256-t64 (HMAC-SHA256 truncated to 64 bits) | F: `cryHashHmac`+`cryHashSha2256` | C: only builds with libcrypto (`p4full`, `p4dbg`, `p4huge`); not `p4none`/`p4nocr`/`p4tiny`-style builds | C: same | **X**: no SHA-256 helper in XDP; hand-written SHA-256 likely exceeds verifier/complexity budgets | **X**: 64 SHA-256 rounds per block exceed pipeline stages | X |
| 0x2F pathsec-crc32-repro (paper prototype; not secure) | F | F | F | F | C | C |
| 0x00 legacy PolKA (no PoT) | unchanged | unchanged | unchanged | unchanged | unchanged | currently excluded (`-polka`) |

**mPolKA (multicast) with PoT is out of the initial scope.** A tree has no single ordered path, so Eq. 1-2 do not define a value. Configuration that combines `tunnel mode mpolka` with PoT will be rejected, not silently ignored. This needs your approval.

Evidence each cell must produce before it is marked done: J, P, D, X need golden-vector conformance plus an end-to-end self-test. X adds a verifier load log with kernel version. T needs a `bf-p4c` resource report, stages and PHV, and a model or ASIC run. A cell found infeasible gets a reproducible build log, an alternative profile and an approval request.

Why Tofino needs special care for nodeIDs: the current program holds **one** CRC16 polynomial per switch (default entry of `hash.algorithm`). Java sends a nodeID per interface, so all PolKA interfaces on one Tofino must share one `localId`. PoT inherits this: one CRC4EVER nodeID per Tofino. A per-port nodeID would need a different P4 design.
