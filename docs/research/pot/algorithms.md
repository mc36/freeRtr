# PoT algorithm specifications

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests. CRC4EVER parameters approved as D3 (ADR-0003).

Each algorithm keeps its own mathematics; only the header and contracts are shared. Wherever the papers are silent, the choice below is a VixESrtr extension and is named as such.

### CRC4EVER (0x01 crc4ever-crc32c, 0x02 crc4ever-crc32c-rb)

- **CRC**: CRC-32C (Castagnoli): poly 0x1EDC6F41, init 0xFFFFFFFF, reflected in and out, xorout 0xFFFFFFFF, check(“123456789”) = 0xE3069283. *Extension*: the paper only says “CRC32”, and the reference P4 has no CRC32 update. CRC-32C has hardware support on x86 SSE4.2 and ARMv8, `java.util.zip.CRC32C` in Java, and is expressible as a Tofino `CRCPolynomial`.
- **Per-hop input (10 bytes, big-endian)**: `nodeID` as 32 bits (`coeffs[localId].intCoeff()`, 17 significant bits for degree 16) ‖ `out` as 16 bits (the decoded next-node index, exactly the value PolKA forwards on) ‖ `PoTᵢ₋₁` as 32 bits. This is Eq. 1 with freeRtr’s logical next index as portID.
- **PoT₀**: 0x01 uses 0x00000000 (faithful). 0x02 uses CRC-32C(profileID ‖ routeID) (*extension*: binds the chain start to the route). Different semantics, so different IDs.
- **Who contributes**: transit nodes `ids[0..n-2]`, i.e. each node that decodes a non-zero index. The tail does not contribute; it compares against the reference. The headend is not in `ids[]` and only inserts PoT₀.
- **Reference**: `ref = fold(PoT₀, i=0..n-2: CRC32C(nodeID(ids[i]) ‖ ids[i+1] ‖ acc))`. Because nodeIDs are deterministic from `crcBase/count`, the tail computes it locally from the profile’s hop list; no secret and no central controller needed.
- **Physical adjacency** is not included in v1: the headend cannot predict another node’s local interface choice. Including it would be a later profile.
- **Limitations**: CRC is linear and every input is public. Anyone can compute a valid proof for any path, so this detects misconfiguration, FIB corruption and accidental deviation, **not deliberate forgery**. Random-error collision probability is about 2⁻³² per packet. A node that forwards without updating is detected; a node that recomputes the expected value is not.

### PoT-PolKA Shamir (0x10 shamir-m31)

- **Field**: M = 2³¹ − 1 (Mersenne prime), values in 32-bit fields, always < M. *Extension*: the paper’s example uses M = 31; the reference P4 uses 16-bit fields.
- **Controller (per profile, n = number of transit nodes, threshold n)**: Poly1 of degree < n, secret S = Poly1(0). Poly2 of degree < n whose non-constant coefficients are secret per profile; its constant term is the per-packet RND. Distinct non-zero xᵢ. Per node: `cᵢ = (Poly1(xᵢ) + Poly2₍ₙₒₙ₋ₖₒₙₛₜ₎(xᵢ)) mod M` and `LPCᵢ = ∏ⱼ≠ᵢ (0 − xⱼ)/(xᵢ − xⱼ) mod M`.
- **Ingress**: RND uniform in \[0, M) per packet; CML = 0.
- **Transit (Eq. 2)**: `CML ← (CML + ((cᵢ + RND) mod M) · LPCᵢ) mod M`. Equivalent split for hardware: `kᵢ = cᵢ·LPCᵢ mod M` precomputed, so per packet only `RND·LPCᵢ mod M` is variable.
- **Egress (Eq. 3)**: PASS iff `CML == (S + RND) mod M`.
- **Bounded arithmetic**: the product is < 2⁶². Reduce with two Mersenne folds `x = (x & M) + (x >> 31)`, then one conditional subtract. The paper’s Algorithm 1 does a single fold and one subtract, which is only valid for inputs < 2²ᴮ; tests cover the boundary.
- **Golden vector from the paper (Fig. 9)**: M = 31, (x, y, P2, LPC) = (1,16,17,8), (3,15,22,23), (5,7,14,11), (7,23,10,21), S = 10, RND = 45. Expected CML after each hop: 16, 30, 13, 24; VERIFY = 24. Hand-checked for this plan; Java must reproduce it in M4 before any network test.
- **Transit state**: per profile (cᵢ, LPCᵢ) or (kᵢ, LPCᵢ), keyed by profile ID. This matches the paper’s routeID-keyed table and is not table-free.
- **Tofino**: the variable product `RND·LPCᵢ` is the obstacle. Candidate: 8 nibble tables per profile with entries `LPCᵢ·v·2⁴ʲ mod M`, then an adder tree with folds. Feasibility is unknown until compiled. Fallback 0x11 “shamir-m31-fixed” (RND constant per profile, as in the reference P4) is weaker: CML becomes a per-route constant. It would ship only with explicit approval.
- **Randomness**: Java `SecureRandom`; C via `getrandom()`-seeded generator; XDP `bpf_get_prandom_u32` and Tofino `Random<>` are not cryptographic. RND is sent in clear in every case.
- **Limitations (paper)**: no traversal-order verification, no replay or pre-replay protection. A compromised node leaks its share; with threshold n, any node can be skipped only with the help of that node’s share.

### PathSec (0x20, 0x21, 0x22, 0x2F)

- **Construction**: keyed version of Eq. 2. `L₀ = MAC(K₀, algID ‖ epoch ‖ profileID ‖ routeID ‖ seq)` at ingress with ingress key K₀. Per transit hop: `Lᵢ = MAC(Kᵢ, nodeID ‖ out ‖ pad16 ‖ Lᵢ₋₁)`, truncated to the tag length. The route, sequence number and epoch enter once through L₀; the chain carries them forward. The per-hop input stays at 12 or 16 bytes, which matters for Tofino.
- **Primitives**: HalfSipHash-2-4 (64-bit key, 32-bit tag), SipHash-2-4 (128-bit key, 64-bit tag), HMAC-SHA256 truncated to 64 bits. 0x2F reproduces the paper’s CRC32 prototype for comparison only and is marked insecure in CLI and docs.
- **Keys**: one key per node per epoch, known to that node and to the egress verifier only. The verifier recomputes the full chain, so egress cost is n MACs per verified packet. Optional sampling (verify every N-th packet, R-PS-5) follows the paper’s probe model.
- **Replay**: the 64-bit `seq` counts per profile at ingress; the epoch increments on every rekey and restart. The egress keeps a sliding window (default 1024) per profile and rejects duplicates and too-old packets. A timestamp alone is not replay protection. Capability per backend: Java/C full window; DPDK needs one window owner per profile (RSS steering) or a lock; XDP uses a global map with `bpf_spin_lock`; Tofino can only offer a monotonic high-water mark, which rejects reordered packets.
- **Security reality**: a 32-bit tag gives about 2⁻³² forgery probability per attempt, and HalfSipHash has a smaller security margin than SipHash. Profile 0x20 is “hardware-compatible keyed authentication”, not equivalent to 0x22. Results must always name the profile.
- **Placement on Tofino**: transit-only for PathSec. Egress verification (n MACs) is assigned to a software verifier (Java or DPDK) until measured otherwise.
- **Out of initial scope**: blockchain auditing (paper Sec. III-D). The egress counters and an export hook are the interface a later audit project would consume.
