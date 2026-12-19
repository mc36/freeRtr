# ADR-0002: Logical next-node index as outputIdentifier

- Status: accepted
- Date: 2026-12-19 (decision D2)

## Context

All three papers chain a per-hop value over (nodeID, portID, previous proof). In freeRtr, the value decoded from the routeID is not a physical port. `clntPolka.workDoer` encodes the next node's IGP segment-routing index (`segrouIdx`) for each hop (`src/org/freertr/clnt/clntPolka.java:313-368`; `ifcPolka.routeNextValue`). Each node resolves that index to an adjacency through `fwd.actualIU` and its routing table (`ipMpls.java:819-849`). The headend cannot predict which local interface another node will use.

## Decision

`outputIdentifier` is the 16-bit decoded next-node index, exactly the value PolKA forwards on. The tail decodes 0 and does not contribute. The resolved physical adjacency is not part of v1 proofs.

## Consequences

- The headend and the egress can compute references from the hop list and the deterministic nodeIDs alone.
- A node that forwards to the right next node over a different local link is not detected. A later profile may bind the adjacency, with a separate algorithm ID.

## Alternatives considered

- Physical egress port or interface ID: not predictable by the headend or verifier without extra topology state.
