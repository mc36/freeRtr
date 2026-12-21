#!/bin/sh
# BMv2 dataplane node (r2 in the .tst): same port layout as misc/p4bmv2/r.sh
#   eth1 = management link to r1 (10.11.12.111, controller 10.10.10.227)
#   eth2 = CPU port 64 (r1 "interconnect"), eth3..eth6 = ports 1..4 (sdn1..sdn4)
for i in 1 2 3 4 5 6; do while [ ! -e /sys/class/net/eth$i ]; do sleep 1; done; done
ip link set eth1 up
ip addr add 10.11.12.111/24 dev eth1
ip route add 10.10.10.227/32 via 10.11.12.254 dev eth1
for i in 2 3 4 5 6; do ip link set eth$i up promisc on; done
simple_switch_grpc -i 64@eth2 -i 1@eth3 -i 2@eth4 -i 3@eth5 -i 4@eth6 --thrift-port 9090 --no-p4 \
  -- --grpc-server-addr 127.0.0.1:9559 > /dp/switch.log 2>&1 &
sleep 3
cd /dp
while true; do
  PYTHONDONTWRITEBYTECODE=1 /root/p4-python-venv/bin/python -u forwarder.py --polka --freerouter_address 10.10.10.227 --freerouter_port 9080 >> /dp/forwarder.log 2>&1
  sleep 2
done
