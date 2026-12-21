# ADR-0004: PoT out of scope for mPolKA

- Status: accepted
- Date: 2026-12-19 (decision D4)

## Context

mPolKA decodes a bitmap of next nodes and replicates the packet (`ipMpls.java:852-900`, `p4emu_fwd.h:2346-2372`). The published PoT equations assume one ordered path; a tree has no single chain or single verifier.

## Decision

PoT applies to unicast PolKA only. The PolKA version byte inside a PoT packet must be 0; otherwise the packet is MALFORMED. Configuring a PoT profile on `tunnel mode mpolka` is rejected with an error.

## Consequences

- No silent fallback: multicast traffic is either plain mPolKA or rejected configuration.
- Multicast PoT can be studied later as its own profile.
