# BMv2: preliminary functional checks only

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19). Sections marked *proposed* still need maintainer review in their pull requests.

PolKA itself is currently excluded from BMv2 tests (`p4lang1.ini: -polka`) and uses `HashAlgorithm.crc16`, not the node polynomial. Fixing that is a prerequisite: switch to `crc16_custom` with the polynomial set from `polkapoly` through the runtime, then enable `polka` in `p4lang1.ini`. This is separate small work; maintainers should decide whether it belongs to the PoT initiative. BMv2 results are never used as performance evidence.
