# VixESrtr PRD: rebranding, REST API and central controller

2026-12-14

## Context and goals

VixESrtr is the unified fork of freeRtr with the RARE dataplane (Tofino 1/2, XDP and DPDK). It needs three things: its own identity, a predictable REST API, and a central controller written in Go that discovers and manages every router in the network.

Today the router exposes only a minimal HTTP API, in `servHttpUtil.sendOneApi`. It lives under the `.api.` prefix, accepts only GET, returns plain text, and mixes verb and command in the URL (for example `.api./show/ip/route`). There is no central view of the network: each router is reached on its own through the CLI, SSH or telnet.

Goals:

1. Rename the product to **VixESrtr** in binaries, banner, CLI, scripts and packages, with its own semantic versioning.
2. Provide a JSON REST API v1 for configuration and monitoring, using only what already exists in the Java code.
3. Deliver a web dashboard with a Go backend that accepts router registrations, shows the network state and applies configuration centrally.
4. Manage routers that sit behind NAT over a NATS message bus: the connection always starts from the router and is authenticated with a token, then with the router's own key.
5. Deploy and test everything automatically with Docker Compose, using open-p4studio and the Tofino model for the P4 dataplane.

Success metric: a new router, configured only with the controller's IP, shows up in the dashboard within 60 s, and the operator can read and change its configuration without opening the CLI.

## Scope

| Item | In scope | Out of scope |
| --- | --- | --- |
| Rebranding | Displayed name, banner, `show version`, user-agent, CDP/LLDP, jar, `src/*.sh` and `misc/**/*.sh` scripts, Docker/deb packages, docs | Renaming the Java package `org.freertr` and the CLI commands |
| REST API | JSON `/api/v1` on top of the current `servHttp`, with authentication, HTTP verbs and error codes | gRPC, gNMI and full NETCONF/YANG |
| Controller | Go backend, enrollment tokens, discovery by registration, router-initiated control channel (works behind NAT), inventory, state view, configuration editing, history | Intent-based service orchestration (VPN, PolKA), multi-tenancy, controller high availability |
| Lab, deployment and tests | Docker Compose lab with open-p4studio (Tofino model `tf1`/`tf2`), XDP and DPDK profiles, automated suites and CI | Tests on physical Tofino hardware; performance benchmarks on the model |
| Router–controller bus | NATS: embedded `nats-server` in the Go controller, own NATS client (`clntNats`) in VixESrtr with no new libraries | JetStream, NATS clustering and leaf nodes in v1; gRPC |
| Java dependencies | Only classes shipped with the standard JVM and classes created by freeRtr/VixESrtr | Any additional library (Jackson, Gson, Jetty, Netty, grpc-java, Spring, etc.) |

The `org.freertr` package stays as it is so that upstream merges remain cheap. The name changes only where users see it.

## Requirement 1: VixESrtr name and versioning

The name comes from a single place, `src/org/freertr/util/version.java`, and propagates from there. Today `version.name = "freeRouter"` feeds `cfgInit.versionName` (banner and `show version`), `cfgInit.versionAgent` (HTTP user-agent), the CDP platform TLV and SSTP. The current version is a date (`year`, `month`, `day`) plus `state = "-cur"`.

### Versioning

- Adopt SemVer `MAJOR.MINOR.PATCH` in `version.java`, with `major`, `minor` and `patch` fields plus the `state` suffix (`-dev`, `-rc1`, or empty for a release).
- Store the upstream base in `upstreamBase`, for example `freeRtr 26.11.16`, to track which freeRtr version a release came from.
- Banner and `show version`: `VixESrtr v1.0.0 (based on freeRtr 26.11.16)`. User-agent: `VixESrtr/1.0.0`.
- The git tag `v1.0.0` and the field in `version.java` must match; a release script (`tools/release.sh`) fails if they do not.
- `homeUrl` points to `https://github.com/pinglab-ifes/VixESrtr`.

### What to change

| Location | Change |
| --- | --- |
| `version.java` | `name = "VixESrtr"`, SemVer fields, `upstreamBase`, `homeUrl` |
| `cfgInit.java` | Build `versionNumber`, `versionName` and `versionAgent` from SemVer |
| UI strings containing freeRtr/freeRouter (3 Java files today) | Replace with the new name |
| `rtr.jar` | Build `vixesrtr.jar`; keep `rtr.jar` as a copy or link for one release |
| 47 `.sh` scripts in `src/` and `misc/` | Jar, image and package names, and messages |
| `misc/docker`, deb packaging, `Makefile`, `tools/build-tofino.sh` | Image, package and systemd service name (`vixesrtr.service`) |
| README, `UNIFIED.md`, `NOTICE` | New name; `NOTICE` keeps "based on freeRtr" and the RARE attribution |

### Acceptance criteria

- `grep -rIiE 'freeRouter|freeRtr'` outside `NOTICE`, `LICENSES/`, `third_party/` and the `org.freertr` package returns nothing visible to users.
- `show version` and the banner show `VixESrtr v<semver>` and the upstream base.
- A full build (`src/c.sh` and equivalents) produces `vixesrtr.jar`, and the `src/t*.sh` tests pass with no change in behavior.

## Requirement 2: REST API v1

The new API runs inside the existing `servHttp`, under `/api/v1`, and answers in JSON. It reuses three pieces of the code: the command executor in `servHttpUtil` (`doOneExec`, `userConfig`), the `userFormat.tableMode.json` table mode, and the `encJson`/`encJsonEntry` classes. The current `.api.` path keeps working for at least one release, marked as deprecated.

### Resources

| Method and path | Purpose | Permission |
| --- | --- | --- |
| `GET /api/v1/system` | Name, SemVer version, uptime, hostname, platform and dataplane (XDP, DPDK, Tofino) | `show` |
| `GET /api/v1/interfaces` and `/interfaces/{name}` | State, addresses, counters | `show` |
| `GET /api/v1/routes/{vrf}?af=ipv4` | Routing table | `show` |
| `GET /api/v1/neighbors/{protocol}` | BGP, OSPF, IS-IS, LDP neighbors | `show` |
| `GET /api/v1/polka/counters` | PolKA and M-PolKA counters from the dataplane | `show` |
| `GET /api/v1/show?cmd=...` | Output of any `show` command, as JSON (tabular output) or text | `show` |
| `GET /api/v1/config` | Running-config as text and by section | `config` |
| `GET /api/v1/config/sections/{section}` | One configuration block, for example `interface ethernet1` | `config` |
| `PUT /api/v1/config/sections/{section}` | Replaces the block | `config` |
| `PATCH /api/v1/config` | List of lines applied in order, with a result per line | `config` |
| `DELETE /api/v1/config/sections/{section}` | Removes the block (`no ...`) | `config` |
| `POST /api/v1/config/commit` | Saves the configuration (`write`) | `config` |
| `POST /api/v1/exec` | Exec command, with a JSON body | `exec` |

### Contract

- Success responses: `200`, `201` or `204`, body `{"data": ...}`.
- Errors: `400` invalid line, `401` no credentials, `403` not allowed, `404` resource not found, `409` version conflict, `500` internal error. Body `{"error": {"code": "...", "message": "...", "line": "..."}}`.
- Every configuration response carries an `ETag` with the running-config hash; `PUT`, `PATCH` and `DELETE` accept `If-Match` so they do not overwrite another operator's change.
- Configuration through `PATCH` is applied line by line with `userHelp.repairLine`, as today; the response lists what was accepted and what was rejected. Automatic rollback is left for a future version.
- The OpenAPI 3 specification lives in `docs/api/openapi.yaml` and is served at `GET /api/v1/openapi.yaml`.

### Authentication and router configuration

- Reuse the `servHttpHost` authentication (AAA list) with HTTP Basic over TLS, plus a per-client Bearer token for scripts and tools. The controller does not use this path: it calls the same handlers over NATS (Requirement 4).
- Permissions follow the bits that already exist in `servHttpUtil` (`show`, `config`, `exec`, `ipinfo`, `script`). CLI example: `api rest show config exec`.
- Without TLS the API answers only on `127.0.0.1`, so credentials are never exposed on the network.

### Acceptance criteria

- Every resource in the table has a test in `src/t*.sh` that uses `curl` and validates the JSON.
- The output of `GET /interfaces` matches `show interface summary` taken at the same moment.
- No new import outside `java.*`, `javax.*` and `org.freertr.*`.

## Requirement 3: central controller with a Go dashboard

The controller is a single Go service that serves the dashboard, issues tokens and runs the NATS message bus that connects it to every router. The connection always starts from the router: the operator sets the controller address and an enrollment token in VixESrtr, and the router opens an outbound TLS connection to the NATS server and keeps it open. The controller's read and configuration requests reach the router as NATS messages over that same connection. This is why the router works behind NAT, CGNAT, or a firewall that only allows outbound traffic.

```mermaid
flowchart LR
  OP[Operator<br/>browser] --> DASH
  subgraph CTL[Go controller]
    DASH[Web dashboard<br/>inventory, state, editing]
    TOK[Tokens and auth<br/>enrollment, router NKEYs]
    NATS[Embedded NATS server<br/>TLS :4222]
    SVC[Router service<br/>requests, heartbeats, events]
    DB[(Database<br/>inventory, tokens, audit)]
  end
  NAT{{NAT / firewall<br/>outbound only}}
  subgraph RTR[VixESrtr router Java - N routers]
    AG[NATS agent<br/>clntNats, controller block]
    API[API v1 handlers<br/>same as REST]
    DP[Dataplane<br/>XDP, DPDK, Tofino 1/2]
  end
  AG -- 1. opens outbound TLS --> NAT --> NATS
  NATS -. 2. requests on vixes.rtr.id.req .-> AG
  AG --> API --> DP
  SVC --- NATS
  NATS --- TOK
```

1: the router agent connects to NATS, enrolls with the token, then subscribes to its own subjects and publishes heartbeats. 2: the controller sends requests as NATS messages; the router runs them with the same REST API v1 handlers and replies.

### Router configuration

A new CLI block, built on a new NATS client written inside `org.freertr` (Requirement 4) and the reconnect pattern of `cfgTlmtry`/`clntTelemetry`:

```
controller central
 address ctl.example.net
 port 4222
 vrf mgmt
 source loopback0
 enroll-token vixes_enr_7Q4K...      ! first contact only
 trust-fingerprint sha256:AB12...   ! controller certificate pin
 keepalive 30
```

On first start the agent generates an NKEY key pair (Ed25519) for the router and adds `nkey-seed <encrypted>` to the block (encrypted like the other passwords in the configuration). The public key is the router ID. After enrollment the agent removes `enroll-token`. The operator saves it with `write`.

`show controller` shows the NATS connection state (connecting, connected, pending, approved, rejected, revoked), the router ID, the server URL in use, the last heartbeat sent and the last request received.

### Discovery and connection flow

1. The operator creates an enrollment token in the dashboard (see Requirement 5) and puts it in the router's `controller` block.
2. The router opens TLS to `address:port`, checks the certificate pin and connects to NATS using the enrollment token. That login only allows publishing to `vixes.enroll`.
3. The router sends an enrollment request to `vixes.enroll` with its public NKEY, hostname, SemVer version and dataplane. The private key never leaves the router.
4. Valid token with auto-approval: the controller registers the public key and replies `approved`. Valid token without auto-approval: the reply is `pending`, and the router repeats the request every 30 s until an operator approves or rejects it.
5. Once approved, the router reconnects to NATS with its NKEY (signing the server nonce). From then on the enrollment token is no longer used.
6. The router subscribes to `vixes.rtr.<id>.req` and `vixes.rtr.<id>.ctl`, and publishes a heartbeat to `vixes.rtr.<id>.hb` every 30 s. With no heartbeat for 90 s, the dashboard marks the router **unreachable**.
7. If the connection drops, the router reconnects with exponential backoff from 1 s to 60 s, with random jitter, and subscribes again.

### NAT and reachability

- The router only needs outbound TCP to the controller on port 4222. No port is opened on the router.
- The controller identifies the router by its NKEY, never by source IP. Several routers behind the same public IP work.
- NATS client pings every 30 s keep the NAT mapping alive even on CGNAT with short timeouts.
- The controller needs a reachable address (public IP or port forwarding).
- The router's HTTP REST API still exists for direct access and scripts, but the controller does not depend on it.

### Dashboard features

| Feature | Description | Phase |
| --- | --- | --- |
| Inventory | Router list with state, version, dataplane, uptime, observed public IP and last heartbeat | 4 |
| Tokens | Create, list and revoke enrollment tokens; the secret is shown only once | 4 |
| Approval | Approve, reject and revoke routers; revoking disconnects the router from NATS immediately | 4 |
| Router detail | Interfaces, routes, neighbors and PolKA/M-PolKA counters read over NATS | 4 |
| Configuration editor | View the running-config, edit a block, review the diff and apply with `If-Match` | 5 |
| Bulk apply | The same change on a group of routers, with a result per router | 5 |
| Live events | Interface, neighbor and config events streamed from `vixes.rtr.*.evt.>` | 5 |
| Audit | Who changed what, where, when and with what result | 5 |
| Topology | Graph built from LLDP/CDP and IGP neighbors | 5 |
| Users | Local login with read and write roles | 4 |

### Go implementation

- `controller/` folder in the same repository: `cmd/vixesrtr-controller`, `internal/bus` (embedded NATS server, authentication and permissions), `internal/routers` (requests, heartbeats, events), `internal/tokens`, `internal/store`, `web/` with templates and assets embedded through `embed`.
- NATS: the controller embeds `nats-server` (`github.com/nats-io/nats-server/v2`) and talks to it in-process with `nats.go` (`github.com/nats-io/nats.go`). Both are Apache 2.0. Router logins are checked against the controller database through the server's custom client authentication hook, so approving or revoking a router takes effect with no config reload.
- Everything else uses the standard library: `net/http` for the dashboard and the controller API, `crypto/*` for tokens.
- Controller API for the dashboard: `/api/v1/routers`, `/api/v1/routers/{id}/config`, `/api/v1/routers/{id}/approve`, `/api/v1/tokens`, `/api/v1/audit`. A request to a router becomes a NATS request on `vixes.rtr.<id>.req`, with a 30 s timeout. Bulk apply publishes one request per router and collects the replies.
- A single static binary, with a Dockerfile and a systemd unit. Running NATS as a separate server (`nats-server` container or cluster) is supported by configuration, for sites that already run NATS.

### Acceptance criteria

- A router with only the `controller` block shows up in the dashboard within 60 s.
- A router behind NAT, with no inbound port open, can be read and configured from the dashboard.
- An enrollment without a valid token never gets past `vixes.enroll`, and no router is approved without the token or a manual approval.
- A change made in the dashboard shows up in the router's `show running-config` and in the audit log.
- With the controller down, the router keeps routing, retries with exponential backoff and only logs the failure.

## Requirement 4: NATS protocol client in VixESrtr

Routers and controller talk over [NATS](https://docs.nats.io/reference/reference-protocols/nats-protocol). The router does not embed the official Java client (`jnats`): that would break the dependency policy. VixESrtr gets its own NATS client, `clntNats`, written inside `org.freertr` with JVM classes and the project's existing TLS, JSON and crypto code.

### Why NATS

| Point | NATS | Own line protocol over TLS | gRPC |
| --- | --- | --- | --- |
| NAT | Router dials out | Router dials out | Router dials out (bidirectional stream) |
| One request to many routers | Native (publish to a subject or group) | Loop in the controller | Loop in the controller |
| Events other systems can read | Native subjects | Custom | Custom streams |
| Router-side code | `clntNats`, a small text protocol | Agent only | HTTP/2 + protobuf stream handling; `secHttp2` support for long bidirectional streams unverified |
| Controller-side code | `nats-server` + `nats.go` (Apache 2.0) | Standard library only | `grpc-go` + protobuf |
| Ecosystem | `nats` CLI, monitoring, clustering, leaf nodes | None | grpcurl, gNMI |

Decision: NATS for the router–controller bus. The REST API v1 stays for direct access and other tools.

### `clntNats`: protocol subset to implement

Core NATS client protocol over TCP, text control lines ending in `\r\n`:

| Operation | Direction | Use in VixESrtr |
| --- | --- | --- |
| `INFO {json}` | server → client | Server ID, `max_payload`, `tls_required`, `nonce`, `headers`, `connect_urls` |
| `CONNECT {json}` | client → server | `verbose:false`, `pedantic:false`, `headers:true`, `no_responders:true`, `name`, `lang:"java-vixesrtr"`, `version`, and either `auth_token` (enrollment) or `nkey` + `sig` (Ed25519 signature of the nonce) |
| `PUB` / `HPUB` | client → server | Heartbeats, events, replies, enrollment requests |
| `SUB` / `UNSUB` | client → server | `vixes.rtr.<id>.req`, `vixes.rtr.<id>.ctl`, `vixes.grp.<group>.req`, the reply inbox |
| `MSG` / `HMSG` | server → client | Incoming requests and replies; `HMSG` carries `NATS/1.0` headers such as `503` for no responders |
| `PING` / `PONG` | both | Keepalive every 30 s; two missed `PONG`s close and reconnect |
| `+OK` / `-ERR` | server → client | `-ERR` logged; authorization errors move the agent to `rejected` or `revoked` |

Client behavior:

- TLS: when `INFO` says `tls_required`, upgrade the same socket to TLS before `CONNECT` (the project already upgrades open sockets in other clients). The server certificate is checked against `trust-fingerprint`.
- NKEY: seed and public key use the NATS base32 encoding with prefix byte and CRC16. Signing uses Ed25519 from `java.security` (JDK 15+), allowed by the dependency policy.
- Request/reply: the client subscribes once to `_INBOX.<id>.*` and sends requests with a unique reply subject, matching replies by subject.
- Limits: payloads above `max_payload` (default 1 MiB) are refused locally; large outputs are split into pages by the API handler.
- Reconnect: exponential backoff with jitter, rotate through `connect_urls`, resubscribe and resend nothing that was in flight (the controller retries on timeout).
- Out of scope for v1: JetStream, queue groups on the router, WebSocket transport.

### Subjects and permissions

| Subject | Publisher | Subscriber | Content |
| --- | --- | --- | --- |
| `vixes.enroll` | router (enrollment login only) | controller | Enrollment request: public NKEY, hostname, version, dataplane |
| `vixes.rtr.<id>.req` | controller | router `<id>` | API request: `method`, `path`, `body`, `if_match` |
| `vixes.grp.<group>.req` | controller | routers in `<group>` | Same request to a whole group (bulk apply) |
| `vixes.rtr.<id>.ctl` | controller | router `<id>` | Control: `revoke`, `rename`, `group`, `resync` |
| `vixes.rtr.<id>.hb` | router `<id>` | controller | Heartbeat every 30 s: uptime, version, dataplane, config hash |
| `vixes.rtr.<id>.evt.<kind>` | router `<id>` | controller, other consumers | Events: `iface`, `neighbor`, `config`, `polka` |
| reply subjects | the side answering | the side asking | `status` (HTTP code), `etag`, `body` |

Permissions are enforced by the NATS server, not by trust in the router:

- Enrollment login (enrollment token): publish only `vixes.enroll`; subscribe only to its own reply inbox.
- Router login (NKEY `<id>`): subscribe to `vixes.rtr.<id>.req`, `vixes.rtr.<id>.ctl`, its group subjects and `_INBOX.<id>.>`; publish to `vixes.rtr.<id>.hb`, `vixes.rtr.<id>.evt.>` and to the reply subject of requests it receives (`allow_responses`). It cannot read or write another router's subjects.
- Controller: everything under `vixes.>`.
- Router-to-router messages are denied in v1. If a later feature needs them, they get their own subjects (`vixes.peer.>`) and explicit grants per group.

### Message format

Payloads are JSON. `request` reuses the REST API v1 paths and status codes, so the router has one set of handlers for HTTP and NATS.

```
SUB vixes.rtr.UDXU4R...7Q.req 1
MSG vixes.rtr.UDXU4R...7Q.req 1 _INBOX.ctl.9f2a 58
{"v":1,"method":"GET","path":"/api/v1/interfaces"}
PUB _INBOX.ctl.9f2a 41
{"v":1,"status":200,"body":{"data":[...]}}
```

### Acceptance criteria

- `clntNats` connects to an unmodified `nats-server` with TLS, token and NKEY auth, and passes interoperability tests against the `nats` CLI (`nats req`, `nats sub`, `nats pub`).
- A router cannot subscribe to or publish on another router's subjects; the server returns a permissions error and the attempt is logged.
- No new import outside `java.*`, `javax.*` and `org.freertr.*`.

## Requirement 5: token system in the controller

The controller issues enrollment tokens and keeps the public NKEYs of approved routers. The router receives the token from the operator and creates its own key pair.

| Type | Form | Created by | Use | Validity |
| --- | --- | --- | --- | --- |
| Enrollment token | `vixes_enr_` + secret | Operator, in the dashboard or through the controller API | NATS `auth_token` of the enrollment login and field of the `vixes.enroll` request | Expires (default 24 h), use limit (default 1), revocable |
| Router NKEY | Ed25519 key pair, public key `U...` | The router itself | NATS login of that router from then on | Until revoked or rotated |

Rules:

- Token secrets are 32 bytes from `crypto/rand`, base32-encoded. The database stores only the SHA-256; the secret is shown once on screen or in the API response.
- The prefix makes leaked tokens easy to find in logs and repositories with a simple search.
- Enrollment token attributes: name, creator, creation time, expiry, `max_uses`, `uses`, `auto_approve` (approve with no manual step) and an optional group applied to the router.
- The controller stores only router public keys. A stolen database gives no way to log in as a router.
- Revoking a router removes its public key, disconnects its NATS connection immediately and sends `revoke` on `vixes.rtr.<id>.ctl` when possible. Revoking an enrollment token does not affect routers that are already approved.
- Rotation: the controller sends `rotate` on `vixes.rtr.<id>.ctl`; the router creates a new key pair, sends the new public key signed with the old key, and reconnects with the new one.
- Tokens are compared in constant time (`crypto/subtle`), and enrollment attempts are rate-limited per source IP to slow down brute force.
- Every creation, use, approval, rotation and revocation goes into the audit log.

Controller API:

| Method and path | Purpose |
| --- | --- |
| `POST /api/v1/tokens` | Creates an enrollment token; returns the secret once |
| `GET /api/v1/tokens` | Lists tokens, without secrets |
| `DELETE /api/v1/tokens/{id}` | Revokes the token |
| `POST /api/v1/routers/{id}/approve` | Approves a pending router |
| `POST /api/v1/routers/{id}/reject` | Rejects the router |
| `POST /api/v1/routers/{id}/revoke` | Revokes the router key and disconnects it |
| `POST /api/v1/routers/{id}/rotate` | Starts a key rotation |

## Requirement 6: Docker Compose deployment and automated tests with open-p4studio

One command brings up a full lab, and one command runs every test suite against it, locally and in CI. The lab compiles the Tofino P4 program with [open-p4studio](https://github.com/p4lang/open-p4studio), runs it on the Tofino model, and connects it to VixESrtr and the Go controller. No Tofino hardware is needed.

```
make lab TARGET=tf1        # docker compose --profile tf1 up -d
make test TARGET=tf1       # docker compose run --rm tester all
make lab-down
```

### What open-p4studio provides

Checked against the open-p4studio README, `Dockerfile`, `run_tofino_model.sh`, `run_switchd.sh` and `run_p4_tests.sh` on 2026-12-14:

- Build with `./p4studio/p4studio profile apply <profile.yaml>`; the upstream `Dockerfile` uses `ubuntu:22.04` and `p4studio/profiles/docker.yaml` and sets `SDE=/open-p4studio`, `SDE_INSTALL=/open-p4studio/install`.
- The P4 compiler comes from the p4c submodule; the installed binary is `p4c`, and the upstream Docker image adds a `bf-p4c` symlink to it.
- Model targets: `--arch tf1|tf2|tf2m|tf3`. VixESrtr tests `tf1` and `tf2`.
- Building needs x86_64 (bf-drivers ships a precompiled x86_64 binary).
- `veth_setup.sh` creates the veth pairs; `run_tofino_model.sh -p <prog> --arch <arch> -f <ports.json>` maps model ports to veths; `run_switchd.sh -p <prog> --arch <arch>` starts `bf_switchd` (status port 7777, needs huge pages); initialization takes one to two minutes.

VixESrtr already has the pieces that connect to it: `bf_forwarder.py` talks to BF Runtime gRPC (default `127.0.0.1:50052`) and to the router's p4lang server (default port 9080), and `misc/p4bf/ports1.json`/`ports2.json` describe the model ports.

### Images

| Image | Base and contents | Notes |
| --- | --- | --- |
| `vixesrtr/p4studio` | Upstream open-p4studio `Dockerfile`, pinned to a commit, plus the Python packages `bf_forwarder.py` needs | Heavy build; pushed to a registry and reused by CI |
| `vixesrtr/router` | Debian slim + JRE + `vixesrtr.jar` | Java only; follows the router dependency policy |
| `vixesrtr/controller` | Static Go binary on a distroless or scratch base | |
| `vixesrtr/tester` | Python 3, scapy, PTF, curl, jq, `openssl`, `nats` CLI | Test tooling may use libraries; the dependency policy applies only to the router Java code |

### Services in `compose.yaml`

| Service | Command | Network |
| --- | --- | --- |
| `p4-build` (one-shot) | `tools/build-tofino.sh` with `p4c`, for `tf1` or `tf2` and the selected `c-*.sh` profile (for example `-DHAVE_POLKA -DHAVE_MPOLKA`); writes to the `p4-artifacts` volume | none |
| `tofino-model` | `veth_setup.sh`, then `run_tofino_model.sh -p bf_router --arch $ARCH -f ports.json -q` | owns the shared dataplane namespace; privileged |
| `switchd` | `run_switchd.sh -p bf_router --arch $ARCH`; healthy when port 7777 answers | `network_mode: service:tofino-model`; huge pages |
| `bf-forwarder` | `bf_forwarder.py --bfruntime-address 127.0.0.1:50052 --freerouter-address router --freerouter-port 9080` | shares the dataplane namespace; reaches `router` on `mgmt` |
| `router` | VixESrtr with `server p4lang` and the lab config | `mgmt` |
| `router-nat` | Second VixESrtr router with software dataplane, behind NAT | `site-a` only |
| `nat-gw` | iptables `MASQUERADE` from `site-a` to `wan` | `site-a` and `wan` |
| `controller` | Go controller with embedded NATS (port 4222) and its database | `mgmt` and `wan` |
| `tester` | Runs the suites below | shares the dataplane namespace to inject and capture packets on the model veths; also on `mgmt` |

Compose profiles select the target: `tf1`, `tf2`, plus `xdp` and `dpdk` for the software dataplanes (`p4xdp` on veths in a privileged container, DPDK with `net_af_packet` vdevs).

### Test suites

| Suite | What it checks | Tooling |
| --- | --- | --- |
| `build` | `bf_router.p4` compiles for `tf1` and `tf2` with every `c-*.sh` profile; the resource report is kept as an artifact | `p4c` in `p4-build` |
| `dataplane` | Packets through the Tofino model: IPv4/IPv6 routing, MPLS, PolKA unicast, M-PolKA replication (bit 0 local delivery, bits 1+ copies per neighbor subset), PolKA/M-PolKA counters reported to the router | scapy/PTF in `tester` |
| `control-plane` | The existing freeRtr tester (`java -jar vixesrtr.jar test tester ...`) with the `cfg/*.tst` cases that do not need qemu | `router` image |
| `api` | Each REST API v1 resource, status codes, `ETag`/`If-Match` | curl + jq |
| `controller` | Enroll with a token, pending/approve, reject, revoke, rotate; NATS permissions (a router cannot touch another router's subjects); `router-nat` enrolls and is configured through NAT; controller restart and router reconnection with backoff | Go tests + `nats` CLI + `tester` |
| `nats-client` | `clntNats` against an unmodified `nats-server`: TLS, token, NKEY, request/reply, headers, reconnect | `nats` CLI + `router` image |
| `e2e` | A change in the dashboard API reaches the router config, the router programs the model through `bf_forwarder`, and a packet test confirms the new forwarding | all services |

Every suite exits non-zero on failure and writes logs, pcaps and JUnit XML to `test-results/`.

### CI

- Pull requests: `build` for `tf1` and `tf2`, plus `api`, `controller` and a smoke subset of `dataplane` on `tf1`.
- Nightly: every suite on `tf1` and `tf2`, plus `xdp` and `dpdk`.
- Runners: x86_64 Linux with privileged containers and huge pages. The `vixesrtr/p4studio` image is cached so a run does not rebuild open-p4studio.
- Timeouts account for the one to two minutes the model and `bf_switchd` need to come up; health checks gate each stage instead of fixed sleeps.

### Deployment

`compose.deploy.yaml` deploys the controller (and its database) and, for labs, software-dataplane routers. Physical Tofino switches keep running the vendor or open SDE on the switch itself; deploying to hardware is out of scope for this requirement.

### Acceptance criteria

- `make lab TARGET=tf1` and `make lab TARGET=tf2` bring up all services healthy on a clean x86_64 host with Docker.
- `make test` runs every suite and exits non-zero on any failure.
- The M-PolKA dataplane tests pass on the Tofino model for `tf1` and `tf2`.
- The NAT test proves a router with no inbound port is enrolled, read and configured by the controller.
- The open-p4studio commit and every image are pinned; the same commit produces the same results.

## Licensing

The repository has mixed licensing, because freeRtr's CC BY-SA 4.0 requires changes to its code to stay under the same license.

| Part | License |
| --- | --- |
| Go controller and dashboard (`controller/`) | Apache 2.0. It is a separate program that talks to the router only through NATS and the API; it copies no freeRtr code. Its NATS modules (`nats-server`, `nats.go`) are Apache 2.0 |
| P4 and Python for the Tofino dataplane (`misc/p4bf`) and the M-PolKA and counter changes | Apache 2.0, like the RARE originals |
| Project scripts and docs (`tools/`, `Makefile`, `UNIFIED.md`, `PRD.md`) | Apache 2.0 |
| Router Java code (`src/org/freertr`), including rebranding, REST API, `clntNats` and the NATS agent | CC BY-SA 4.0, mandatory |
| RARE and freeRtr files without a license header | Follow their origin, which declares no license; see `NOTICE` |

New Apache 2.0 files carry the header `Copyright 2026-present VixESrtr contributors`. Putting the whole router under Apache 2.0 would require the freeRtr author to relicense it.

## Constraints, security and non-functional requirements

### Dependency policy for the router (freeRtr/VixESrtr Java code)

No additional libraries may be added to the router. Java code may use only:

1. Classes shipped with the standard Java runtime (the JDK/JVM modules, `java.*` and `javax.*`).
2. Classes written by the freeRtr/VixESrtr project itself (`org.freertr.*`).

This rule has no exceptions for convenience: no third-party jars, no Maven/Gradle dependencies, no vendored source copied from other projects, and no JNI bindings to external libraries. Anything new that would normally come from a library (JSON, HTTP/2, TLS, protobuf, a protocol client) is built on the classes the project already has or written inside `org.freertr`. The build keeps producing a single self-contained jar that runs with nothing but a standard JVM.

Enforcement: CI fails on any import outside `java.*`, `javax.*` and `org.freertr.*`, and on any jar added to the build classpath.

### Other constraints

The router remains a jar that depends only on the JDK. Everything new on the Java side uses existing classes: `servHttp`/`servHttpHost` for the REST API, the project's TLS sockets and the new `clntNats` for the NATS bus, `encJson` for JSON, `cryCertificate` for certificates and pinning, `java.security` Ed25519 for NKEYs, and `cfgAll`/`userConfig` for configuration.

| Area | Requirement |
| --- | --- |
| Java dependencies | Only standard JVM classes and classes created by freeRtr/VixESrtr (see Dependency policy); CI fails on any import outside `java.*`, `javax.*` and `org.freertr.*` |
| Go dependencies | Standard library (`net/http`, `html/template`, `crypto/tls`, `crypto/rand`, `encoding/json`, `embed`) plus `nats-server`, `nats.go` and one database driver; every other module needs a justification in the PR |
| Transport | NATS only over TLS 1.2+; controller certificate pinned on the router |
| Connection direction | Always from the router to the NATS server; no inbound port is needed on the router |
| Registration | Only with a valid enrollment token; without `auto_approve`, the router stays pending until manual approval |
| Credentials | One NKEY per router, created on the router, revocable and rotatable; the database stores only token hashes and public keys |
| Audit | Every configuration change and every token event records user, router, diff and result |
| Scale | One controller keeps 500 NATS connections with a 30 s heartbeat and state collection every 60 s |
| Bus authorization | Per-router subject permissions enforced by the NATS server; router-to-router messages denied |
| Router load | The API and the agent use less than 5% CPU in steady state; collection must not affect the control plane |
| Controller failure | The router keeps operating normally without the controller; central management is optional |
| Compatibility | The `.api.` path and the CLI stay unchanged for at least one release |

## Phases, risks and open questions

The order follows the dependencies: the NATS agent reuses the API handlers, and the API exposes the new name and version.

0. **Phase 0: lab and CI.** `vixesrtr/p4studio` image, `compose.yaml` with the `tf1`/`tf2` profiles, `build` and `dataplane` suites (including M-PolKA), CI on pull requests. Each later phase adds its suite (`api`, `controller`, `e2e`) as it lands.
1. **Phase 1: rebranding and SemVer.** `version.java`, `cfgInit`, jar, scripts, Docker and docs. Deliverable: release `v1.0.0-rc1` with the new `show version` and the current tests passing.
2. **Phase 2: read-only REST API v1.** `system`, `interfaces`, `routes`, `neighbors`, `polka/counters`, `show`, plus OpenAPI and authentication. Deliverable: `curl` tests in CI.
3. **Phase 3: write REST API v1.** `config` with `PUT`/`PATCH`/`DELETE`, `ETag`/`If-Match`, `commit` and `exec`.
4. **Phase 4: tokens, NATS and minimal controller.** `clntNats` with its interoperability tests, embedded NATS with per-router permissions, tokens and NKEY enrollment, `controller` block on the router, heartbeats and reconnection, inventory and approval in the dashboard. Deliverable: the 60 s criterion with the router behind NAT.
5. **Phase 5: central management.** Configuration editing with diff, bulk apply, events, audit, topology and PolKA counters on screen.

### Risks

| Risk | Impact | Mitigation |
| --- | --- | --- |
| Merging with upstream freeRtr becomes expensive | Upstream fixes arrive late | Keep `org.freertr` and the CLI; concentrate name changes in `version.java` |
| `show` command output is not structured | Poor JSON for some resources | Use `tableMode.json` where there is a table; documented plain-text fallback |
| Line-by-line configuration with no transaction | Partial change if one line fails | Per-line response, `If-Match`, rollback in a future version |
| Leaked enrollment token | Rogue router in the inventory | Short expiry, single use, manual approval by default, audit |
| Compromised controller | Configuration of the whole network changed | User roles, audit, pinning on the router, option to disable remote writes (`controller ... read-only`) |
| Own NATS client in Java | Protocol bugs or gaps that `jnats` would not have | Small protocol subset, interoperability tests against the `nats` CLI and an unmodified `nats-server` in CI |
| Embedded NATS server in the controller | Bus goes down with the controller | Routers keep routing; option to run NATS as a separate server or cluster |
| open-p4studio build is heavy and can break on upstream changes | Slow or red CI | Pin the commit, cache the image in a registry, update on purpose |
| The open p4c Tofino backend may differ from Intel's `bf-p4c` in resource allocation | Program fits in the lab but not on a real switch, or the opposite | Keep the compiler report as an artifact; validate on hardware before releases |
| Tofino model is slow and functional only | Tests pass but say nothing about line rate | Model tests are functional only; performance is measured on hardware |
| CI runners must allow privileged containers and huge pages | Hosted runners may refuse | Self-hosted x86_64 runner for the dataplane suites |
| VixESrtr name not checked for trademark conflicts | Forced rename after launch | Check trademark registrations before the public launch |

### Open questions

- [ ] Is the jar renamed to `vixesrtr.jar`, or does `rtr.jar` stay so third-party scripts do not break?
- [ ] Is the first version `1.0.0`, or `0.1.0` until the API stabilizes?
- [ ] Which database for the controller: SQLite (simple install) or PostgreSQL (multiple operators and scale)?
- [ ] Does the frontend use `html/template` with minimal JavaScript, or a separate SPA?
- [ ] Does the agent save the credential to the startup-config on its own (automatic `write`), or leave it to the operator?
- [ ] Embedded `nats-server` by default, or a separate NATS server from day one?
- [ ] Should a later version use JetStream to keep event history and queue requests for offline routers?
- [ ] Which registry hosts the `vixesrtr/*` images, and who runs the self-hosted CI runner?
- [ ] Should `tf3` (Tofino 3 model) be added to the matrix, or stay out until there is a use case?
- [ ] Dataplane tests: reuse PTF through `run_p4_tests.sh`, or keep only scapy-based tests in `tester`?
