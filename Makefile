# Unified entry point. Wraps the upstream scripts; each target needs its own toolchain.
.PHONY: help control-plane xdp dpdk tofino1 tofino2 sync-check
help:
	@echo "targets: control-plane xdp dpdk tofino1 tofino2 sync-check"
control-plane:   ## Java freeRtr (needs JDK)
	cd src && ./c.sh
xdp:             ## XDP/eBPF dataplane (needs clang, libbpf)
	cd misc/native && ./c.sh
dpdk:            ## DPDK dataplane p4dpdk (needs libdpdk; see misc/forward)
	cd misc/forward && ./c.sh
tofino1:         ## needs Intel/Barefoot SDE ($$SDE)
	tools/build-tofino.sh tofino
tofino2:
	tools/build-tofino.sh tofino2
sync-check:      ## compare misc/p4bf with the vendored RARE copy
	diff -rq misc/p4bf/include third_party/rare/p4src/include || true
