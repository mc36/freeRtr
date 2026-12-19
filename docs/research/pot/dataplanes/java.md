# Java dataplane: modification map

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests.

| File | Change |
| --- | --- |
| new `src/org/freertr/pot/*` | algorithms, codec, profiles, generator, vectors |
| new `src/org/freertr/ifc/ifcPolkaPot.java` | 0x88B5 handler: parse, length checks, transit update, egress verify, strip, then reuse PolKA delivery |
| `ip/ipMpls.java:786-850` | extract the index → adjacency resolution into a helper shared by PolKA and PoT; legacy behaviour unchanged |
| `ip/ipIfc.java`, `ipIfc4.java:271`, `ipIfc6.java:402`, `ipIfcLoop.java:142` | `sendPolkaPot(pck, nexthop)` |
| `clnt/clntPolka.java:163, 180-195, 313-368` | profile reference; PoT send path; MTU minus header; expose `ids[]` for reference computation |
| `pack/packHolder.java:375-379, 451-455` | PoT fields cleared and deep-copied |
| `cfg/cfgIfc.java` (`doCfgPolka`, `doCfgTunnel`, `update2polka` at :5873, `setup2polka`, `getConfig` near :7042) | `polka pot`, `tunnel pot-profile`, handler registration on `ethtyp` |
| new `cfg/cfgPotProf.java` + `cfgAll` registration | global `pot-profile` |
| `user/userShow.java:2388-2440`, `userExec.java:2062-2067` | show commands; `test pot vectors` |
| `util/debugger.java` | `ifcPolkaPotEvnt` flag |
| `serv/servP4langConn.java` (:263, :3038-3053, :4985, :5144) | capability parsing, `pot*` export, counters, fail-closed rule |
