# VixESrtr unified tree

Single tree for the VixESrtr control plane (based on freeRtr) plus the RARE/P4 dataplanes.

| Piece | Location |
|---|---|
| Control plane (Java) | `src/` |
| XDP / DPDK / other native dataplanes | `misc/forward/`, `misc/native/`, `misc/p4emu/` |
| Tofino 1/2 P4 + BFRT control (`bf_forwarder.py`) | `misc/p4bf/` |
| RARE (GEANT) snapshot, lab models, WEDGE100BF32X, SDE profiles | `third_party/rare/` (history preserved) |

Remotes: `upstream-freertr` (mc36/freeRtr), `upstream-rare` (GEANT bitbucket).
`make help` lists build targets; `tools/build-tofino.sh tofino2` builds for Tofino 2.

Status: scaffolding only. Targets wrap upstream scripts and have NOT yet been built/tested here
(no JDK build run, no DPDK headers, no Tofino SDE on this machine).

## M-PolKA on Tofino 1/2 (version 1)

Build with `-DHAVE_POLKA -DHAVE_MPOLKA` (`misc/p4bf/c-polka.sh`).
The crc result is a bitmap: bit0 = deliver locally (decapsulate, route inner packet),
bit i+1 = copy to the i-th neighbor of the vrf (ordered by polka index).

- edge encapsulation: `mpolroute4/6` -> `act_ipv{4,6}_mpolka_encap_set_nexthop` (version=1)
- ingress `tbl_mpolka (vrf, bitmap)` -> `act_mpolka_route` (bitmap 1) or `act_mpolka_repl(mgid, sess)`
- `bf_forwarder` pre-builds one PRE multicast group per non-empty subset of neighbors
  (`rare/api/mpolkaidx.py`); egress `tbl_mcast (sess, rid)` -> `act_neigh` picks each copy's nexthop

Limits: max 8 neighbors per vrf, vrf id < 128; bit0 combined with other bits only replicates
(the local copy is NOT delivered; needs recirculation, not implemented).
Not compiled or run on hardware/model yet: only the Python logic was simulated with mocks
and the preprocessor structure of the P4 checked.
