#!/bin/sh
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
# Runs p4emu (libpcap) or p4xdp on veth pairs for the freeRtr self tester.
# Takes the p4udp.bin arguments, so the tester can use it as an "other" image:
#   veth-dp.sh <pcap|xdp> <ctrl addr> <ctrl port> <cpuport> <laddr> <raddr> <lport rport>...
# The dataplane owns a<lport>; rawInt joins b<lport> to the router's udp socket.
kind=$1 caddr=$2 cport=$3 cpu=$4 laddr=$5 raddr=$6
shift 6
bin=$(cd "$(dirname "$0")/../../binTmp" && pwd)
ifs=""
cleanup() {
  for i in $ifs; do ip link del "$i" 2> /dev/null; done
}
trap cleanup EXIT
trap 'exit 1' TERM INT

while [ $# -ge 2 ]; do
  a=a$1 b=b$1
  ip link del "$a" 2> /dev/null
  ip link add "$a" mtu 3000 type veth peer name "$b" mtu 3000 || exit 1
  ifs="$ifs $a"
  for i in "$a" "$b"; do
    ethtool -K "$i" gro off gso off tso off tx off rx off rxvlan off txvlan off > /dev/null 2>&1
  done
  # native xdp redirect over veth needs an xdp program on the peer too
  if [ "$kind" = xdp ]; then
    ip link set "$b" xdpdrv obj "$bin/p4xdp_pass.bin" sec p4xdp_pass || exit 1
  fi
  ip link set "$a" up
  ip link set "$b" up
  # rawInt exits on icmp port unreachable, which happens until the router is up
  ( while [ -e "/sys/class/net/$b" ]; do
      "$bin/rawInt.bin" "$b" "$1" "$raddr" "$2" "$laddr" < /dev/null > /dev/null 2>&1
      sleep 0.2
    done ) &
  shift 2
done

# the dataplane prints every command it gets, keep them for replaying
log="$bin/dp-$cport.log"
case $kind in
  pcap) "$bin/p4emu.bin" "$caddr" "$cport" "$cpu" $ifs > "$log" 2>&1 ;;
  xdp) "$bin/p4xdp_user.bin" "$caddr" "$cport" "$cpu" drv $ifs > "$log" 2>&1 ;;
esac
