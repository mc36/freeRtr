# Tofino: modification map

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests.

- `include/hdr_polka.p4`: new `polka_pot_t` common header and per-algorithm body headers; `cst_ethertype.p4`: `ETHERTYPE_POLKA_POT`; `ig_prs_hdr.p4`: parser states for 0x88B5 under `HAVE_POLKA_POT`.
- New `include/ig_ctl_polka_pot.p4`: CRC-32C `Hash<bit<32>>` over (nodeID, decoded index, proof); verifier compare against `tbl_pot_prof`; strip on success; drop on failure in enforce.
- New compile profile `c-polka-pot.sh` (`-DHAVE_POLKA -DHAVE_POLKA_POT`) and test profile `cfg/p4lang3xx.ini` with `polka pot` tokens.
- Controller `rare/api/potnode.py`, `potprof.py`, `potroute4/6.py`; `bf_forwarder/message_loop.py` dispatch; capability tokens.
- Evidence per profile: `bf-p4c` stage and resource report, tofino-model run, then ASIC run at measured rate. HalfSipHash follows Yoo & Chen (SPIN’21), which uses recirculation; the number of passes per hop is measured, not assumed.
- The single global CRC16 polynomial constraint applies (feasibility section).
