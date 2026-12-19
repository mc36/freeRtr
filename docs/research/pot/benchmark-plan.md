# PoT benchmark plan

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests.

## Benchmark methodology

- Compare legacy PolKA, crc4ever, shamir-m31 and each pathsec profile, per target. Hold topology, packet sizes (64, 256, 512, 1500 B), traffic mix and policy (monitor vs enforce) constant across compared cells.
- Metrics: RTT and one-way latency, throughput (Gbps, Mpps), CPU cycles per packet (`p4bench` already measures the engine), memory and table entries, header overhead, path length 2-10, concurrent profiles 1 to 10k, verdict counts, migration loss and convergence time, configuration push time. For Tofino: `bf-p4c` stages, PHV, SRAM/TCAM, hash units, recirculation passes, then measured packet rate.
- Generators: TRex or pktgen-DPDK for rate tests; ping/hping for RTT; at least 10 runs, reporting median and 95% interval.
- Reproducibility manifest per result: VixESrtr SHA, upstream SHA, profile IDs, configs, scripts, kernel, DPDK, clang, `bf-sde` versions, NIC firmware, hardware, raw datasets. Predictions such as “line rate” are labelled predictions until measured.
