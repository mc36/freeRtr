#!/bin/bash
###############################################################################
#
# Copyright 2026-present VixESrtr contributors
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
###############################################################################
#
# Runs in the open-p4studio image: tofino-model + bf_switchd + bf_forwarder.py,
# driven by fakectl.py instead of freeRtr.  usage: inside.sh <tofino|tofino2>
target=${1:-tofino}
out=/w/out/$target
case $target in
  tofino) arch=tf1; fam=Tofino; cpu=64; dev="1 2 3 4" ;;
  tofino2) arch=tf2; fam=Tofino2; cpu=2; dev="8 9 10 11" ;;
esac
cat > /tmp/bf_router.conf <<X
{
  "chip_list": [ { "chip_family": "$fam", "instance": 0, "pcie_sysfs_prefix": "/sys/devices/pci0000:00/0000:00:03.0/0000:05:00.0", "pcie_int_mode": 1, "sds_fw_path": "share/tofino_sds_fw/avago/firmware" } ],
  "instance": 0,
  "p4_devices": [ { "device-id": 0, "agent0": "lib/libpltfm_mgr.so",
    "p4_programs": [ { "program-name": "bf_router", "bfrt-config": "$out/bfrt.json",
      "p4_pipelines": [ { "p4_pipeline_name": "pipe", "config": "$out/pipe/$target.bin", "context": "$out/pipe/context.json", "pipe_scope": [0, 1, 2, 3] } ] } ] } ]
}
X
ports=""
json='{"PortToIf": ['
for p in $dev $cpu; do
  ip link add m$p type veth peer name p$p
  for i in m$p p$p; do ip link set $i mtu 3000 up; done
  json="$json{\"device_port\": $p, \"if\": \"m$p\"},"
  [ $p != $cpu ] && ports="$ports p$p"
done
echo "${json%,}]}" > /tmp/ports.json
cd $SDE
./run_tofino_model.sh -p bf_router -c /tmp/bf_router.conf -f /tmp/ports.json --arch $arch -q > /w/log-model.txt 2>&1 &
sleep 5
./run_switchd.sh -c /tmp/bf_router.conf --arch $arch < /dev/null > /w/log-switchd.txt 2>&1 &
for i in $(seq 1 120); do
  python3 -c 'import socket; socket.create_connection(("127.0.0.1", 50052), 1)' 2> /dev/null && break
  sleep 3
done
DEV_PORTS="$dev" python3 /w/fakectl.py /w/polka-cmds.txt $ports > /w/log-fakectl.txt 2>&1 &
ctl=$!
sleep 2
cd /w/p4bf
# rare looks for the python 3.9 tree of the Intel SDE, open-p4studio ships 3.10
py=$(ls -d $SDE_INSTALL/lib/python3*/site-packages | head -1)
export PYTHONPATH=$py:$py/tofino:$py/tofino/bfrt_grpc:/w/stubs
python3 bf_forwarder.py --freerouter-address 127.0.0.1 --freerouter-port 9080 --p4-program-name bf_router > /w/log-forwarder.txt 2>&1 &
fwd=$!
wait -n $ctl $fwd
rc=$?
kill -0 $ctl 2> /dev/null && { echo "bf_forwarder.py died"; tail -n 20 /w/log-forwarder.txt; rc=1; }
grep -E '^(PASS|FAIL|RESULT)' /w/log-fakectl.txt
exit $rc
