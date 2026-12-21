#!/bin/sh
# Run inside the dp node before the lab is destroyed: shows that BMv2 itself
# handled PolKA (hit counters of tbl_polka and of the PolKA encap routes) and
# how much traffic reached the CPU port (eth2) compared to the data ports.
cli() { printf '%s\n' "$@" | simple_switch_CLI --thrift-port 9090 2>/dev/null; }
dump_hits() {   # $1 table, $2 direct counter, $3 optional action filter
  # handles are printed in hex; counter_read wants a decimal index and prints "(B bytes, P packets)"
  cli "table_dump $1" | awk -v f="$3" '/Dumping entry/{h=$3} /Dumping default entry/{h=""} /Action entry/{ if (h!="" && (f=="" || index($0,f))) print h" "$0 }' |
  while read -r h rest; do
    c=$(cli "counter_read $2 $((h))" | grep -o '[0-9]* packets' | head -1)
    echo "$1 entry $h ${c:-? packets} | $rest"
  done
}
echo "== tbl_polka (transit and egress decode)"
dump_hits ig_ctl.ig_ctl_polka.tbl_polka ig_ctl.ig_ctl_polka.stats
echo "== PolKA headend routes (IPv4 / IPv6 LPM)"
dump_hits ig_ctl.ig_ctl_ipv4.tbl_ipv4_fib_lpm ig_ctl.ig_ctl_ipv4.statsR polka
dump_hits ig_ctl.ig_ctl_ipv6.tbl_ipv6_fib_lpm ig_ctl.ig_ctl_ipv6.statsR polka
echo "== interface packet counters (eth2 = CPU port 64, eth3..eth6 = ports 1..4)"
for i in 2 3 4 5 6; do
  printf 'eth%s rx=%s tx=%s\n' "$i" "$(cat /sys/class/net/eth$i/statistics/rx_packets)" "$(cat /sys/class/net/eth$i/statistics/tx_packets)"
done
