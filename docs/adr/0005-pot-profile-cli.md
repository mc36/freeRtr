# ADR-0005: Named PoT profile object and CLI shape

- Status: accepted
- Date: 2026-12-19 (decision D5)

## Context

Algorithm, hop list, keys or shares, epoch and policy must match on the headend, transit nodes and the egress verifier. freeRtr has no central controller; each router's Java process configures itself and its dataplane.

## Decision

- Global `pot-profile <name>` object: `id`, `algorithm`, `vrf`, `path`, `policy off|monitor|enforce`, `epoch`, and per-algorithm parameters (`share`, `key`, `secret`, `sample`, `replay-window`).
- Interface `polka pot <algorithms>`: accept and update PoT packets as transit on that interface.
- Tunnel `tunnel pot-profile <name>`: attach a profile to a PolKA headend.
- Show: `show polka pot algorithms|profiles|counters|capabilities|routeid`. Test: `test pot vectors <algorithm>`. Debug: `debug polka pot`.
- Secrets are encrypted in running config and masked in every show, log and debug output.

Exact keyword spelling is validated against `cfgAll`/`cfgIfc` conventions in the M1 pull request.

## Consequences

- One generated block per profile can be pushed to every node on the path.
- Adds a new top-level configuration object.

## Alternatives considered

- Per-tunnel `tunnel pot enable` / `tunnel pot algorithm <name>`: simpler for the headend but leaves transit and verifier configuration without a shared object.
