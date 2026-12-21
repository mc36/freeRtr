#!/bin/sh
# Phase F2: run a freeRtr p4lang PolKA self-test end to end on BMv2 in Containerlab.
# Usage: ./run_e2e.sh [p4lang-rout180|p4lang-rout181]   (after compiling router.p4, see ../README.md)
set -e
here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../../../../.." && pwd)
tst=${1:-p4lang-rout180}
# freeRtr image from this checkout
build=$(mktemp -d)
mkdir -p "$build/iface" "$build/forward"
cp "$repo/src/rtr.jar" "$here/freertr-entry.sh" "$here/Dockerfile.freertr" "$build/"
cp "$repo/misc/iface/rawInt.c" "$build/iface/"
cp "$repo/misc/forward/utils.h" "$build/forward/"
chmod +x "$build/freertr-entry.sh"
docker build -q -t vixesrtr/freertr-test -f "$build/Dockerfile.freertr" "$build" > /dev/null
rm -rf "$build"
docker build -q -t vixesrtr/bmv2-polka-test "$here/.." > /dev/null
# lab
lab="$here/lab-$tst"
# earlier runs leave root-owned files (containers run as root): remove them as root
if [ -e "$lab" ]; then docker run --rm -u 0 -v "$here:/x" vixesrtr/bmv2-polka-test rm -rf "/x/lab-$tst"; fi
python3 "$here/tst2clab.py" "$repo/cfg/$tst.tst" "$lab"
mkdir -p "$lab/dp/p4runtime_lib"
cp "$repo/misc/p4bmv2/forwarder.py" "$repo/misc/p4bmv2/router.json" "$repo/misc/p4bmv2/router.txtpb" "$here/dp-entry.sh" "$here/dp-evidence.sh" "$lab/dp/"
cp "$repo/misc/p4bmv2/p4runtime_lib/"*.py "$lab/dp/p4runtime_lib/"
containerlab deploy -t "$lab/topo.clab.yml" --reconfigure > "$lab/deploy.log" 2>&1
echo "waiting 60s for routers, routing protocol and dataplane sync"
sleep 60
rc=0
python3 "$here/run_tping.py" "$lab" || rc=$?
docker exec clab-polka-e2e-dp sh /dp/dp-evidence.sh > "$lab/evidence.txt" 2>&1 || true
cat "$lab/evidence.txt"
containerlab destroy -t "$lab/topo.clab.yml" --cleanup > "$lab/destroy.log" 2>&1
exit $rc
