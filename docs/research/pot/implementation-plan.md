# PoT implementation plan

Status: approved scope for M1 (decisions D1 to D6, 2026-12-19); D11 and D12 decided the same day. Sections marked *proposed* still need maintainer review in their pull requests. The baseline below describes the repository at planning time; see [Status update](#status-update-2026-12-19) for what changed since.

## Verified baseline

VixESrtr `master` is currently identical to upstream freeRtr. It has no VixESrtr-specific commits and no project governance files. The baseline could not be compiled or tested here.

| Item | Finding | Evidence |
| --- | --- | --- |
| Default branch | `master` (local and `origin/HEAD`) | `git branch -a` |
| Branches | only `master`; no integration/feature branches | `git branch -a` |
| `origin` | https://github.com/pinglab-ifes/VixESrtr.git | `git remote -v` |
| `upstream` | https://github.com/mc36/freeRtr.git, push set to DISABLED | `git remote -v` |
| HEAD | 51a6284f561c0b713aa158b4582fa4774002b6e7 (2026-12-17, mc36) | `git rev-parse HEAD` |
| Divergence from upstream | 0 ahead / 0 behind `upstream/master` at last fetch | `git rev-list --count` |
| Tags | 2,362 inherited tags, scheme `vYY.M.D` (e.g. v26.9.30) | `git tag` |
| AGENTS.md, CONTRIBUTING.md, ROADMAP.md, docs/ | none exist | `find` |
| CI | one workflow, `.github/workflows/codeql.yml`: CodeQL for C (`misc/native/c.sh`), Java (`src/cj.sh`, `cp.sh`, JDK 25), Python; runs on push/PR to `master` | file read |
| Build | no build system; shell scripts. Java: `src/c.sh` with `javac --release 21`. Native: `misc/native/c.sh` (clang, dpdk, libpcap, libbpf, libxdp, liburing, libmnl, libcrypto). Tofino: `misc/p4bf/c-polka.sh` (needs Tofino SDK). | `readme.md`, scripts |
| Self-tests | 4,556 `.tst` files in `cfg/`; `mpls-polka01..21` (Java dataplane); `p4lang-rout180..185` etc. run against dataplane profiles `cfg/p4lang*.ini` | `ls cfg` |
| Local toolchain | macOS 25.5 arm64; javac 17 only; no p4c, no Tofino model, no containerlab; Docker installed but daemon not running | `which`, `java -version` |
| Baseline compile | **Failed to start**: `javac --release 21` → “release version 21 not supported” (JDK 17) | run into scratchpad, tree untouched |
| Native/XDP/DPDK/Tofino builds and self-tests | **Not run**: needs Linux, DPDK, libbpf, Tofino SDK and VM images (`img/` absent) | — |

To record a valid baseline, M0 needs one of three hosts: a Linux x86\_64 machine with JDK 21+ and the native libraries, a Docker-based build image, or a GitHub Actions run. The baseline is `src/c.sh`, `misc/native/c.sh`, then `./tw.sh mpls-polka01..21` and `./twd.sh p4lang-rout180` with `p4lang5.ini` (p4emu over UDP). Tofino and BMv2 runs need their VM images and hardware access.

The last upstream fetch date is unknown. Re-fetch before recording the baseline SHA.

## Status update (2026-12-19)

What exists now, compared with the baseline above:

| Item | State | Reference |
| --- | --- | --- |
| Linux host (D6) | testbed VM `vixesrtr`: Ubuntu 26.04.1, 16 cores, 7.2 GB RAM, Docker, Containerlab 0.83.0; no KVM, so VM-based dataplane tests (`p4lang1.ini`, `p4lang2.ini`, `p4lang4.ini`) cannot run there. Tofino and DPDK hardware access is still open. | #2 |
| CI | `.github/workflows/vixesrtr-ci.yml` in `master`; required checks on `master`: Detect changes, Java build, PolKA self-tests (Java), Native dataplane build, PolKA dataplane self-tests (p4emu). `BMv2 P4 compile` runs but is not required. | #24, #3 |
| Baseline in CI | `mpls-polka01`..`21` 21/21; `p4lang-rout180`..`185` over p4emu 6/6; native build of p4emu, p4dpdk, p4xdp and pcapInt. Upstream SHA and toolchain versions still to record. | #2 |
| BMv2 PolKA (D11) | fixed inside the initiative: `crc16_custom` decode, headend encapsulation, fail-closed controller; validated with golden vectors and `p4lang-rout180`/`181` in Containerlab. Opt-in with `forwarder.py --polka`; `cfg/p4lang1.ini` keeps `-polka`. | #22, #25 |
| Governance (D12) | `integration/pot` created, labels, project board "VixESrtr Research & Development", milestones M0 to M8, issues #2 to #23, branch protection on `master` and `integration/pot` | #3 |

Pre-existing Java findings while building the vectors, not fixed yet:

- `ifcPolka.encodeRouteIdUni` throws when a routeID needs more than 16 bytes (8 or more hops with degree-16 node polynomials); `clntPolka` then keeps the tunnel down.
- `ifcPolka.decodeRouteIdPoly` builds the routeID as a signed `BigInteger`, so routeIDs with the top bit set decode wrongly; it is used only by `show polka routeid` and the `tunnel checksum` self-check.

## Milestones, acceptance criteria and risks

Work proceeds foundation-first: contracts and wire format (M1) before any backend, Java reference (M2) before C, P4 or eBPF, and CRC4EVER everywhere (M3) before the harder algorithms. No dates are proposed; staffing and hardware access decide them.

| Milestone | Delivers | Acceptance criteria | Depends on | Branch(es) |
| --- | --- | --- | --- | --- |
| M0 | baseline, governance, issue breakdown (this plan) | baseline compiled and self-tested on Linux with logs attached; plan approved; open decisions answered | — | none (docs PR after approval) |
| M1 | wire format, framework interfaces, conformance spec, ADRs 0001-0004 | specs merged in `docs/research/pot/`; `potHeader` codec + TC-WF tests green; no behaviour change when PoT off (all `mpls-polka*` and `p4lang-rout18x` still pass) | M0 | `feature/pot-wire-format`, `feature/pot-control-plane` |
| M2 | Java CRC4EVER end to end, golden vectors, minimum CLI and show | TC-E2E for crc4ever green in Java self-tests; vectors file committed; `show polka pot counters` works; secrets n/a | M1 | `feature/pot-java-reference` |
| M3 | CRC4EVER on libpcap, DPDK, XDP, Tofino; capability gating | each backend reproduces vectors; `p4lang-rout19x` green on p4lang2/4/5 ini; Tofino `bf-p4c` report + model run; TC-CAP-gate green; heterogeneous TC-HET green for at least Java + p4emu + XDP | M2 | `feature/pot-crc4ever-{libpcap,dpdk,xdp,tofino}` |
| M4 | Shamir (0x10) Java + backends; Tofino feasibility decision | paper vector reproduced; overflow tests; backends pass vectors; Tofino: either compiled design with resource report, or documented infeasibility + approved alternative | M2 (M3 for backend scaffolding) | `feature/pot-shamir-*` |
| M5 | PathSec 0x20/0x21/0x22 (+0x2F repro) | KATs; replay window tests; per-backend support exactly as approved in the matrix; HalfSipHash on Tofino measured | M2, M3 | `feature/pot-pathsec-*` |
| M6 | complete CLI, profiles, policies, key and epoch management, monitoring | rotation and migration tests (TC-MIG) green; secrets masked everywhere (test greps logs and show output) | M2-M5 incrementally | `feature/pot-control-plane` follow-ups |
| M7 | Containerlab homogeneous and heterogeneous testbeds | topologies in repo, one-command bring-up, TC-HET reproduced outside the tester | M3 (M4, M5 for full coverage) | `feature/pot-containerlab` |
| M8 | benchmarks and validated research releases | datasets + manifests; release tags approved by maintainers | M7 | `research/pot-bench-*` |

### Risks

| Risk | Effect | Mitigation |
| --- | --- | --- |
| No Linux/Tofino/NIC access for the team | M0 and M3+ cannot be evidenced | decide hosts in M0; use CI for Java + native compile; book Tofino time early |
| Tofino stage budget with PolKA + CRC32 + verifier | CRC4EVER may need recirculation | measure in M3; a dedicated PoT profile without unrelated features |
| Shamir RND·LPC on Tofino | 0x10 infeasible on T | nibble-table study; fallback only with approval |
| Upstream churn in `ipMpls`, `servP4langConn`, `p4emu_fwd.h` | merge conflicts | keep PoT in new files; small hooks; sync monthly (governance section) |
| One-nodeID-per-Tofino constraint | topology limits | document; test configs respect it |
| BMv2 PolKA broken | no preliminary P4 path | decide whether to fix inside or outside the PoT initiative |
| Secrets over p4lang | key exposure on shared links | restrict to local/TLS exports (open decision) |
| Over-claiming security | wrong scientific claims | profile named in every result; property table above is normative |

## GitHub governance and collaboration (proposed)

`master` stays the stable default and keeps its name. PoT work lives on a temporary `integration/pot` branch that other researchers never need to touch. Upstream changes arrive only through reviewed `sync/upstream-<date>` PRs. Nothing below has been created; every remote action waits for approval.

### State at planning time (verified)

- One branch, `master`, identical to `upstream/master`. Upstream receives near-daily “automatic commit at releng box” commits from mc36.
- `upstream` push is already DISABLED locally, which is good practice.
- CI: CodeQL only. No build or self-test gate on PRs. Branch protection and project settings could not be inspected without GitHub API access; that is a to-do for M0.
- Inherited tags `vYY.M.D` (2,362). VixESrtr tags must not collide with these.

### Branch model

| Branch | Base | Lifetime | Who |
| --- | --- | --- | --- |
| `master` | — | permanent | maintainers; PR-only |
| `integration/pot` | `master` | until PoT milestones are merged, then deleted | PoT contributors |
| `integration/<project>` | `master` | per research initiative (e.g. Rafael’s), independent of PoT | that project |
| `feature/pot-<scope>` | `integration/pot` (or a named prerequisite) | until merged | one owner each |
| `fix/<scope>` | target branch | short | anyone |
| `research/<experiment>` | any | may never merge; kept if cited | owner |
| `sync/upstream-YYYYMMDD` | `master` | until merged | maintainer on duty |

Order of PoT feature branches: `feature/pot-wire-format` → `feature/pot-control-plane` → `feature/pot-java-reference` → the four `feature/pot-crc4ever-*` in parallel → `feature/pot-shamir-*` and `feature/pot-pathsec-*` per backend → `feature/pot-containerlab`. Only one PR at a time may change `potHeader`, the wire-format spec or the p4lang `pot*` messages; others rebase after it merges.

### Pull request workflow

1. Issue first: problem, owner, requirement IDs (traceability), dependencies, acceptance criteria.
2. Branch from the current `integration/pot`.
3. Small commits: `feat(pot): ...`, `fix(pot): ...`, `test(pot): ...`, `docs(pot): ...`, `chore(upstream): ...`. Upstream uses free-form messages; this convention applies to VixESrtr commits only.
4. PR into `integration/pot`, draft until tests exist. The template asks for: linked issue, algorithms and backends touched, wire/compat impact, security impact, test evidence (logs, vectors, resource reports), hardware gates still pending.
5. One independent review plus green required checks; conversations resolved.
6. Delete merged feature branches; keep `research/*` branches cited by papers, plus a tag.
7. Milestone merges `integration/pot` → `master` by an integration PR after full regression (all `mpls-polka*`, `p4lang-rout18x`, PoT suites) and interoperability evidence. Independently useful pieces (e.g. the `ipMpls` refactor, BMv2 PolKA fix) may go to `master` directly via their own reviewed PR.

### Protection and CI

- `master`: require PR, required checks, resolved conversations, rules apply to administrators, no force-push, no deletion. Required approving reviews: 0, changed from 1 on 2026-12-19 because the project has two developers (#3); reviews are welcome but not required.
- `integration/pot`: the same rules, without required checks until the branch contains the CI workflow.
- Workflow `vixesrtr-ci.yml` with jobs gated by path filters. Implemented (#24, #25): Detect changes, Java build, PolKA self-tests (Java), Native dataplane build, PolKA dataplane self-tests (p4emu), BMv2 P4 compile. Still planned: `vectors`, `p4emu-conformance`, `xdp-conformance`. The original plan:
  - `java-build` (always): JDK 25 as in CodeQL, `src/c.sh`.
  - `selftest-polka` (always): `mpls-polka*` and PoT Java self-tests via `rtr.jar test tester`.
  - `vectors` (when `src/org/freertr/pot/` or vectors change): regenerate and diff.
  - `native-build` (when `misc/forward` changes): `misc/native/c.sh` on Ubuntu with dpdk-dev, libbpf, libxdp, libpcap.
  - `p4emu-conformance` (when `misc/forward` changes): vector harness on p4full.
  - `xdp-conformance`: `BPF_PROG_TEST_RUN`, which may need a privileged or self-hosted runner.
- Manual gates (not CI): Tofino model/ASIC, DPDK on real NICs, performance. Recorded as a PR checklist with attached evidence.
- A failing required check is never bypassed. An unavailable check is stated as unavailable in the PR.

### Upstream synchronization

1. `git fetch upstream`; branch `sync/upstream-YYYYMMDD` from `master`; merge the chosen upstream SHA (no rebase of published history).
2. Resolve conflicts, run the CI plus the PolKA/PoT self-tests, and open a PR recording the upstream SHA range.
3. After merge, active integration branches merge `master` and rerun their suites. Contributors are told in advance when shared forwarding files (`ipMpls`, `servP4langConn`, `p4emu_fwd.h`) change.
4. Suggested cadence: monthly plus on demand. Never push to `upstream`; contributing back to mc36 follows freeRtr’s mailing-list process, by decision.

### Projects, issues and labels

GitHub Project “VixESrtr Research & Development” with columns Backlog, Ready, In progress, In review, Testing, Done, and milestones M0-M8.

Labels: `research:pot`, `algorithm:crc4ever`, `algorithm:shamir`, `algorithm:pathsec`, `dataplane:java`, `dataplane:libpcap`, `dataplane:dpdk`, `dataplane:xdp`, `dataplane:tofino`, `dataplane:bmv2`, `testing`, `documentation`, `upstream`, `bug`, `adr`, `security`, `hardware-gate`. Other projects add their own `research:<name>` labels.

Proposed first issues (owners left blank until agreed):

1. M0: record Linux baseline build and PolKA self-tests
2. M0: inspect and propose branch protection settings
3. M0: add CONTRIBUTING.md, ROADMAP.md, AGENTS.md, ADR template, PR template
4. ADR-0001: separate EtherType 0x88B5 for PoT
5. ADR-0002: logical next index as outputIdentifier
6. ADR-0003: CRC-32C parameters for CRC4EVER
7. ADR-0004: profile object and CLI shape
8. M1: `potHeader` codec and TC-WF tests
9. M1: refactor index → adjacency resolution out of `ipMpls.gotPolkaPack` (no behaviour change)
10. M1: capability token parsing in `servP4langConn`
11. M2: Java CRC4EVER transit, egress, headend
12. M2: golden vector generator and CI diff
13. M3: p4emu CRC4EVER (covers libpcap)
14. M3: DPDK headroom, multicore and benchmark for CRC4EVER
15. M3: XDP CRC4EVER
16. M3: Tofino CRC4EVER + resource report
17. M4: Shamir Java + paper vector
18. M4: Tofino Shamir feasibility study
19. M5: SipHash/HalfSipHash/HMAC primitives + KATs (Java, C)
20. M5: PathSec replay window per backend
21. Separate: BMv2 PolKA uses fixed crc16 (decide owner)
22. Separate, upstream candidate: null check in `ipMpls.java:853`

### Releases and reproducibility

Tags `vixesrtr-v0.1.0` (baseline), `-v0.2.0` (CRC4EVER), `-v0.3.0` (PoT-PolKA), `-v0.4.0` (PathSec), `-v0.5.0` (validated heterogeneous), `-v1.0.0` (stable platform). They are created only after validation and maintainer approval. Each release note carries a manifest: VixESrtr SHA, upstream SHA, algorithm IDs and epochs used, topology and configs, toolchain/SDE/firmware versions, hardware, datasets.

### Documentation boundaries

- `AGENTS.md`: repository-wide rules for humans and coding agents: build and test commands, branch rules, no secrets, English. It does not contain PoT specification.
- `CONTRIBUTING.md`: branches, PRs, reviews, CI, upstream sync.
- `ROADMAP.md`: one section per research initiative; PoT is one entry.
- `docs/adr/NNNN-*.md`: decisions.
- `docs/research/pot/`: README, architecture, scientific-requirements, wire-format, control-plane, implementation-plan, security-model, testing-strategy, benchmark-plan, `dataplanes/{java,libpcap,dpdk,xdp,tofino}.md`. This doc is exported there after approval.
- `readme.md` stays upstream’s, unedited, to avoid sync conflicts.

### Independent research alongside PoT

- Other projects branch from `master` or their own `integration/<project>`; nothing requires `integration/pot`.
- PoT keeps its code in new files and touches shared files only through small hooks, announced in the PR description, so other projects rarely conflict.
- Shared interfaces (p4lang messages, `packHolder`, `ipMpls`) change only through PRs that tag the owners of every active integration branch. A CODEOWNERS file assigns `docs/research/<project>/` to each project.

## Decisions needed before implementation

D1 to D6 were approved on 2026-12-19; D11 and D12 were decided the same day. D6 has its Linux host (the `vixesrtr` testbed); the Tofino and DPDK access holders are still to be named.

- [x] **D1 Wire signal**: new EtherType 0x88B5 (recommended) vs reusing the PolKA version byte (unsafe; bypasses B2/B3).
- [x] **D2 outputIdentifier**: the decoded logical next-node index (recommended), with physical adjacency left for a later profile.
- [x] **D3 CRC4EVER CRC**: CRC-32C with the stated parameters, PoT₀ = 0 for 0x01 and route-bound seed for 0x02.
- [x] **D4 mPolKA**: PoT out of scope for multicast; configuration rejected.
- [x] **D5 CLI shape**: global `pot-profile` object plus `polka pot` and `tunnel pot-profile`, vs the per-tunnel `tunnel pot enable/algorithm` form.
- [x] **D6 Baseline host**: which Linux machine or CI runner records the M0 baseline; who has Tofino (model, SDE version) and DPDK NIC access.
- [ ] **D7 Secret distribution**: operator/orchestrator config only (recommended for v1) vs a signalling protocol; whether p4lang key messages are allowed on non-local exports.
- [ ] **D8 Shamir on Tofino**: accept a feasibility study with possible fallback 0x11 (constant RND), or require exact Eq. 2 per packet and accept a Tofino gap.
- [ ] **D9 PathSec profiles**: approve 0x20 (HalfSipHash, 32-bit tag) as the hardware profile and 0x22 HMAC as software-only; PathSec egress verification on software verifiers only.
- [ ] **D10 Modulus**: M = 2³¹ − 1 for shamir-m31, or another Mersenne prime (2⁶¹ − 1 needs 128-bit products in C and eBPF).
- [x] **D11 BMv2**: fix BMv2 PolKA inside the PoT initiative or as a separate issue. Decided: fixed (#22, #25).
- [x] **D12 Governance**: approve branch model, labels, CI workflow, protection rules and tag prefix `vixesrtr-v`; approve creating `integration/pot` and the first issues. Approved and applied, with required approvals set to 0 (#3).
- [ ] **D13 Upstream contribution**: whether PoT or the small fixes should eventually be offered to freeRtr upstream.

Next steps: complete the M0 baseline (#2) and start M1 with the `potHeader` codec (#9).
