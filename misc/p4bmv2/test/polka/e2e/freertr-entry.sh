#!/bin/sh
# /cfg holds hw.txt, sw.txt and ifaces ("<linux ifc> <rawInt port> <freeRtr port>" per line).
cd /cfg
while read -r ifc loc rem; do
  while [ ! -e "/sys/class/net/$ifc" ]; do sleep 1; done
  ip link set "$ifc" up promisc on
  # rawInt exits when its UDP peer is not listening yet (freeRtr starts below), so keep restarting it
  ( while true; do /opt/freertr/rawInt.bin "$ifc" "$loc" 127.0.0.1 "$rem" 127.0.0.1 >> "/cfg/rawInt-$ifc.log" 2>&1; sleep 1; done ) &
done < ifaces
exec java -Xmx256m -jar /opt/freertr/rtr.jar routers hw.txt sw.txt
