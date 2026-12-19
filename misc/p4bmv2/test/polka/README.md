# PolKA on BMv2: conformance tests

Tests for the experimental PolKA support in the BMv2 dataplane (issue #22). They need a Linux host with Docker and JDK 21+, and use the official images `p4lang/p4c` and `p4lang/behavioral-model`.

| File | Purpose |
| --- | --- |
| `PolkaVectors.java` | generates golden vectors with the Java reference `ifcPolka.decodeRouteIdCrc`, cross-checked against the unsigned GF(2) remainder `routeID mod nodeID` |
| `polka_vectors.txt` | the generated vectors (106 lines, seed 20261219) |
| `polka_hash.p4` | probe program with the same `hash()` call as `include/ig_ctl_polka.p4`; writes the decoded value into the packet |
| `run_vectors.py` | runs the vectors through BMv2 `crc16_custom`, one switch run per node polynomial, plus a wrong-polynomial and an unprogrammed control |
| `test_failclosed.py` | runs `simple_switch_grpc` and the real `forwarder.py --polka` with a fake control plane, and counts `tbl_polka` entries after each step |
| `e2e/` | phase F2: a freeRtr p4lang self-test (`cfg/p4lang-rout180.tst`, `181`) run end to end in Containerlab, with BMv2 instead of the KVM VM |
| `test_forwarding.py`, `run_forwarding.sh`, `Dockerfile` | phase F1: packets through the full `router.p4` (headend IPv4/IPv6, transit, egress, TTL, polynomial change) in a privileged test container with veth ports |

## Running

From the repository root:

```
cd src && ./d.sh && ./cj.sh && ./cp.sh && cd ..
cd misc/p4bmv2
docker run --rm -u $(id -u):$(id -g) -v "$PWD:/p4" -w /p4 p4lang/p4c \
  p4c-bm2-ss --Wwarn --std p4-16 --target bmv2 --arch v1model --p4runtime-files router.txtpb -o router.json router.p4
cd test/polka

# 1. golden vectors (regenerate and compare with the committed file)
javac -cp ../../../../src/rtr.jar -d /tmp/polkavec PolkaVectors.java
java -cp ../../../../src/rtr.jar:/tmp/polkavec PolkaVectors | diff - polka_vectors.txt

# 2. vectors through BMv2
docker run --rm -u $(id -u):$(id -g) -v "$PWD:/p4" -w /p4 p4lang/p4c p4c-bm2-ss --std p4-16 -o polka_hash.json polka_hash.p4
python3 run_vectors.py polka_vectors.txt polka_hash.json p4lang/behavioral-model

# 3. fail-closed polynomial programming
python3 test_failclosed.py ../.. p4lang/behavioral-model

# 4. forwarding through router.p4 (builds the test image, runs a privileged container)
./run_forwarding.sh

# 5. end to end with freeRtr routers (needs containerlab; about 10 minutes each)
e2e/run_e2e.sh p4lang-rout180
e2e/run_e2e.sh p4lang-rout181
```

`run_vectors.py` needs `python3-scapy`. Both scripts exit non-zero on any failure. `test_failclosed.py` uses the host network and ports 9080, 9090 and 9559; its run directories (`polka-fw-runs/`) contain root-owned files from the container. `run_forwarding.sh` runs in its own network namespace and changes nothing on the host network.

## What the tests established

- BMv2 `crc16_custom` with the node polynomial, initial value 0, final XOR 0 and no reflection matches the Java decode for all 106 vectors, including decoded values `0x0000` and `0xFFFF`.
- An unprogrammed `crc16_custom` still decodes and forwards packets, with wrong values. `simple_switch_CLI` exits 0 when it rejects a command. Hence `forwarder.py` installs `tbl_polka` entries only after confirmed programming.
- BMv2 has one polynomial per switch and no way to read it back.
- Through the full `router.p4`: headend encapsulation sets the PolKA TTL from the inner TTL minus one and keeps the inner TTL; transit changes only the PolKA TTL; egress removes the header and routes; an unknown index, a PolKA TTL of 1, or a missing polynomial drop the packet (not punted to the CPU).

## End-to-end lab (e2e/)

`p4lang-rout180`/`181` normally boot BMv2 in a QEMU VM with `-enable-kvm` and `img/p4bmv2.img`. `e2e/` runs the same tests without KVM:

- `tst2clab.py` turns the `.tst` file into a Containerlab lab: each `addrouter` becomes a freeRtr container with the test's own configuration, the `addother` dataplane becomes the BMv2 node `dp`, and links follow the test's `$Na$`/`$Nb$` tokens. A telnet server is added in `vrf v1` for the runner.
- `Dockerfile.freertr` builds a router image from this checkout's `rtr.jar`; `rawInt` bridges each freeRtr interface to the container's Linux interface. `freertr-entry.sh` keeps restarting `rawInt`, which exits while freeRtr is not yet listening.
- `dp-entry.sh` starts `simple_switch_grpc` with the port layout of `misc/p4bmv2/r.sh` and `forwarder.py --polka`, connecting to the controller at 10.10.10.227 as in the original test.
- `run_tping.py` runs the test's `tping` lines over telnet with the tester's semantics (up to rounds + 1 pings, one second apart).
- `dp-evidence.sh` reads BMv2's per-entry hit counters before teardown, to show that the dataplane, not the controller's software path, handled PolKA.
