# IMBoy Cross-Repository Architecture Overview

> Status: CURRENT (repository architecture overview; refer to domain contracts for implementation details)  
> Scope: Core product repositories, independent infrastructure repositories, and documented runtime boundaries  
> Backend architecture: [Architecture overview](./overview.md)  
> Journal integration: [IMBoy Journal integration contract](./imboy-journal-integration-contract.md)

This overview separates repository boundaries, runtime topology, and Journal integration. Deployment enablement and implementation status must come from the relevant code, configuration, and acceptance evidence.

## Diagram 1: Repository Boundaries

Solid lines indicate documented API-consumer relationships. Dashed lines indicate SDK or integration boundaries; they do not imply that every deployment enables or accepts the capability.

```mermaid
flowchart LR
    subgraph Products["Core Product Repositories"]
        APP["imboy-flutter<br/>Flutter client"]
        ADMIN["imboy-admin-frontend<br/>Admin frontend"]
        BE["imboy<br/>Erlang/OTP Backend"]
    end

    subgraph Infrastructure["Independent Infrastructure Repositories"]
        JOURNAL["imboy-journal<br/>Ra event journal"]
        GEO["geo_regions<br/>Region-data SDK"]
        MIGRATE["erlang_migrate<br/>Database migration library"]
        PAY["erlang_pay<br/>Payment gateway library"]
        TEXTGUARD["imboy-textguard<br/>Text-detection service"]
    end

    APP -->|"Consumes REST / WebSocket APIs"| BE
    ADMIN -->|"Consumes Admin APIs"| BE
    APP -.->|"Consumes region SDK"| GEO
    BE -.->|"Integration design; see implementation contract"| JOURNAL
    BE -.->|"Consumer relationship and enablement require verification"| TEXTGUARD
```

No edges are drawn from `erlang_migrate` or `erlang_pay` to the Backend. Repository existence alone does not establish dependency, invocation, or enablement in a particular Backend release.

## Diagram 2: Primary Runtime Topology

This diagram describes the high-level runtime composition documented in the Backend README and attachment protocol. It is not a complete network topology for every deployment.

- Solid lines represent primary paths documented in the repository.
- Dashed lines represent optional, configuration-dependent, or deployment-specific relationships.
- Attachment binary data is shown as a client-authorized direct-transfer path, not as Backend-proxied content.
- RTC is an optional integration and does not infer an exact signaling or media route.

```mermaid
flowchart TB
    APP["Flutter App<br/>iOS / Android / Desktop"]
    ADMIN["Admin Frontend"]
    EDGE["Nginx<br/>TLS / reverse proxy"]
    BE["IMBoy Backend<br/>Erlang/OTP + Cowboy"]

    subgraph Data["Data and Object Storage"]
        PG["PostgreSQL"]
        GARAGE["Garage S3"]
    end

    subgraph Optional["Optional Components"]
        RTC["LiveKit / TURN"]
        PROM["Prometheus"]
        GRAFANA["Grafana"]
    end

    APP -->|"HTTPS / WSS"| EDGE
    ADMIN -->|"HTTPS"| EDGE
    EDGE --> BE

    BE -->|"Business data and queries"| PG

    APP -->|"Upload/download authorization requests"| BE
    APP <-->|"Authorized S3 direct upload/download"| GARAGE
    BE -.->|"Issue or validate object authorization"| GARAGE

    BE -.->|"RTC integration; verify actual signaling and media paths"| RTC
    PROM -.->|"Scrape exposed metrics"| BE
    GRAFANA -->|"Query metrics"| PROM
```

### Diagram 2 limitations

- The Backend README documents PostgreSQL persistence, Garage S3 attachment storage, and API/Admin access through Nginx.
- The attachment protocol defines a short-lived, authorized direct object-storage path. The Backend owns business authorization, but this diagram does not infer that all deployments proxy, cache, or stream attachment bodies through the Backend.
- Customer-service SSE is not shown as the general Admin protocol.
- LiveKit/TURN, Prometheus, and Grafana are deployment-dependent components. Enablement and exact scrape or RTC routes require deployment-specific evidence.

## Diagram 3: Journal Integration Status

The Backend Journal integration contract is currently marked **“Design baseline; not implemented.”** The current C2C call-path review also shows that PostgreSQL staging is still used rather than Journal append. Therefore, the dashed path represents a target design, not verified runtime behaviour.

```mermaid
flowchart LR
    CLIENT["Client"]
    BACKEND["IMBoy Backend<br/>Authorization and business logic"]
    PG["PostgreSQL<br/>Current message writes"]
    JOURNAL["imboy-journal<br/>Ra WAL and replicated log"]
    PROJECTOR["Projector<br/>Target consumer role"]
    PGPROJ["PostgreSQL<br/>Target asynchronous projection"]

    CLIENT -->|"Business request"| BACKEND
    BACKEND -->|"Current C2C write path"| PG

    BACKEND -.->|"Target: durable append; integration incomplete"| JOURNAL
    JOURNAL -.->|"Target: partition reads and checkpoints"| PROJECTOR
    PROJECTOR -.->|"Target: idempotent projection"| PGPROJ
```

### Current status and semantics

- **Current path:** the Journal contract records that C2C writes still use PostgreSQL staging/sequence calls and do not call the Journal writer.
- **Target path:** the Backend authorizes and normalizes an event, then performs a durable append to Journal. A committed event may later be delivered or projected.
- **Projector:** the diagram represents a logical consumer role and does not imply that a separately deployed Projector service already exists.
- **PostgreSQL projection:** the Journal contract requires the business projection and PostgreSQL projector cursor to commit in the same transaction; the Journal retention checkpoint advances after that transaction succeeds. See the domain contract for failure semantics.
- **Acknowledgements remain distinct:** Journal durable ACK, realtime delivery success, and PostgreSQL projection progress represent different states.
- **Full integration is not claimed:** implementing Journal or documenting an integration scheme does not prove that every WebSocket business event has migrated. Use the relevant Backend/Journal commits, configuration, and acceptance evidence.

## Repository Responsibility Summary

| Class | Repository/component | Responsibility boundary |
|---|---|---|
| Core product | `imboy` | Backend, REST/WebSocket, business logic, database access, and deployment |
| Core product | `imboy-flutter` | Flutter client, local data, and device integration |
| Core product | `imboy-admin-frontend` | Administration, customer-service interfaces, and Widget assets |
| Independent infrastructure | `imboy-journal` | Ra event journal; verify Backend integration status in the Journal contract |
| Independent infrastructure | `geo_regions` | Region-data SDK; follow its own consumer contract |
| Independent infrastructure | `erlang_migrate` | Database migration library; callers own migration content and execution policy |
| Independent infrastructure | `erlang_pay` | Payment gateway library; callers own orders, idempotency, settlement, and reconciliation |
| Independent infrastructure | `imboy-textguard` | HTTP/gRPC text detection; callers remain responsible for final moderation decisions |

## Authoritative Documents and Maintenance Rules

- Backend runtime overview and local stack: [Backend README](../../README.md)
- Backend internal layering: [Backend architecture overview](./overview.md)
- Journal implementation status and target contract: [IMBoy Journal integration contract](./imboy-journal-integration-contract.md)
- API and protocol contracts: [API README](../../api/README.md)
- Attachment direct transfer: [direct-v1 attachment protocol](./attachment-direct-transfer-v1-protocol.md)

This overview maintains repository boundaries and authoritative links only. Update the domain-specific source of truth before changing these summaries or diagrams.
