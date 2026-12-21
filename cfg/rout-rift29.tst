description rift dynamic refbw metric

addrouter r1
int eth1 eth 0000.0000.1111 $1a$ $1b$
int eth2 eth 0000.0000.1111 $2a$ $2b$
!
vrf def v1
 rd 1:1
 exit
router rift4 1
 vrf v1
 router 41
 red conn
 exit
router rift6 1
 vrf v1
 router 61
 red conn
 exit
int lo1
 vrf for v1
 ipv4 addr 2.2.2.1 255.255.255.255
 ipv6 addr 4321::1 ffff:ffff:ffff:ffff:ffff:ffff:ffff:ffff
 exit
int eth1
 vrf for v1
 ipv4 addr 1.1.1.1 255.255.255.0
 ipv6 addr 1234::1 ffff::
 router rift4 1 ena
 router rift4 1 metric 100
 router rift6 1 ena
 router rift6 1 metric 100
 exit
int eth2
 vrf for v1
 ipv4 addr 1.1.2.1 255.255.255.0
 ipv6 addr 1235::1 ffff::
 router rift4 1 ena
 router rift4 1 metric 1
 router rift6 1 ena
 router rift6 1 metric 1
 exit
!

addrouter r2
int eth1 eth 0000.0000.2222 $1b$ $1a$
int eth2 eth 0000.0000.2222 $2b$ $2a$
!
vrf def v1
 rd 1:1
 exit
router rift4 1
 vrf v1
 router 42
 reference 100
 red conn
 exit
router rift6 1
 vrf v1
 router 62
 reference 100
 red conn
 exit
int lo1
 vrf for v1
 ipv4 addr 2.2.2.2 255.255.255.255
 ipv6 addr 4321::2 ffff:ffff:ffff:ffff:ffff:ffff:ffff:ffff
 exit
int eth1
 vrf for v1
 ipv4 addr 1.1.1.2 255.255.255.0
 ipv6 addr 1234::2 ffff::
 router rift4 1 ena
 router rift4 1 metric 2
 router rift4 1 dynamic-met mod ref
 router rift6 1 ena
 router rift6 1 metric 2
 router rift6 1 dynamic-met mod ref
 exit
int eth2
 vrf for v1
 ipv4 addr 1.1.2.2 255.255.255.0
 ipv6 addr 1235::2 ffff::
 router rift4 1 ena
 router rift4 1 metric 200
 router rift4 1 dynamic-met mod ref
 router rift6 1 ena
 router rift6 1 metric 200
 router rift6 1 dynamic-met mod ref
 exit
!



r1 tping 100 20 2.2.2.2 vrf v1 sou lo1
r2 tping 100 20 2.2.2.1 vrf v1 sou lo1
r1 tping 100 20 4321::2 vrf v1 sou lo1
r2 tping 100 20 4321::1 vrf v1 sou lo1

r2 output show ipv4 rift 1 nei
r2 output show ipv6 rift 1 nei
r2 output show ipv4 rift 1 dat
r2 output show ipv6 rift 1 dat
r2 output show ipv4 rift 1 tre n
r2 output show ipv6 rift 1 tre n
r2 output show ipv4 route v1
r2 output show ipv6 route v1
