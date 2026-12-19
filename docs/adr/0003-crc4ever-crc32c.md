# ADR-0003: CRC-32C parameters for CRC4EVER

- Status: accepted
- Date: 2026-12-19 (decision D3)

## Context

The CRC4EVER paper defines PoT_i = CRC(nodeID_i || portID_i || PoT_{i-1}) and says CRC32, without parameters, widths or the initial value. The public reference P4 (nerds-ufes/CRC4EVER `p4src/p7_polka.p4`) contains no CRC32 PoT update and no egress check. Interoperability across Java, C, eBPF and P4 requires one exact definition.

## Decision

- CRC-32C (Castagnoli): polynomial 0x1EDC6F41, init 0xFFFFFFFF, reflected input and output, xorout 0xFFFFFFFF; check("123456789") = 0xE3069283.
- Per-hop input, 10 bytes, big-endian: nodeID as 32 bits (`coeffs[localId].intCoeff()`) || next-node index as 16 bits || previous proof as 32 bits.
- Algorithm 0x01 `crc4ever-crc32c`: PoT_0 = 0x00000000.
- Algorithm 0x02 `crc4ever-crc32c-rb`: PoT_0 = CRC-32C(profileID || routeID), a VixESrtr extension binding the chain to the route.
- Transit nodes (non-zero decode) update; the egress compares and does not update.

## Consequences

- Hardware CRC-32C exists on x86 SSE4.2 and ARMv8; Java has `java.util.zip.CRC32C`; Tofino can express it as a `CRCPolynomial<bit<32>>`.
- The parameters are a VixESrtr choice, documented as a deviation from the unspecified published construction.
- CRC is linear and all inputs are public: this detects misconfiguration and accidental deviation, not deliberate forgery.

## Alternatives considered

- CRC-32/ISO-HDLC (0x04C11DB7): equally portable; no hardware instruction on common CPUs.
- A single algorithm ID with a seed parameter: rejected because different semantics need different IDs.
