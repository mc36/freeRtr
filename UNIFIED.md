# freertr-unified

Single tree for the freeRtr control plane plus the RARE/P4 dataplanes.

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
