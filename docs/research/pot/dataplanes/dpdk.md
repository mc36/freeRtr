# DPDK: modification map

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests.

- **Headroom**: encap grows the packet by 32 to 44 bytes; confirm that `preBuff` and mbuf headroom (`RTE_PKTMBUF_HEADROOM`, default 128) cover PolKA + PoT + Ethernet + VLAN. Test at maximum stacking.
- **Multicore**: transit and Shamir tables are read-mostly. Use the same table update discipline the engine uses today (verify which, in M3). Replay windows are per-profile mutable state: steer each profile to one core, or take a per-profile lock, and measure both.
- **Batching**: no algorithm change. Measure Mpps at 64, 512 and 1500 bytes per profile.
- **HW CRC**: optional `rte_hash_crc` (CRC-32C) acceleration; the table implementation stays as reference.
