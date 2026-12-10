# IMBoy 跨仓架构概览

> 状态：CURRENT（跨仓结构概览；详细实现状态以各专项文档为准）  
> 范围：核心产品仓、独立基础设施仓及已知运行时边界  
> 后端内部架构：[架构总览](./overview.md)  
> Journal 集成状态：[IMBoy Journal 集成合同](./imboy-journal-integration-contract.md)

本文将**仓库边界、运行时拓扑和 Journal 集成状态**分成三张图。三者表达不同问题，不应合并解读。部署状态和组件启用情况以对应版本的代码、配置和验收证据为准。

## 图一：仓库边界与职责

实线表示已有文档明确的 API 消费关系。虚线表示 SDK 消费或设计/消费边界，不代表该能力已在所有部署中启用或验收完成。

```mermaid
flowchart LR
    subgraph Products["核心产品仓"]
        APP["imboy-flutter<br/>Flutter 客户端"]
        ADMIN["imboy-admin-frontend<br/>管理后台"]
        BE["imboy<br/>Erlang/OTP Backend"]
    end

    subgraph Infrastructure["独立基础设施仓"]
        JOURNAL["imboy-journal<br/>Ra 事件日志"]
        GEO["geo_regions<br/>地区数据 SDK"]
        MIGRATE["erlang_migrate<br/>数据库迁移库"]
        PAY["erlang_pay<br/>支付网关库"]
        TEXTGUARD["imboy-textguard<br/>文本检测服务"]
    end

    APP -->|"REST / WebSocket API 消费"| BE
    ADMIN -->|"Admin API 消费"| BE
    APP -.->|"地区 SDK 消费"| GEO
    BE -.->|"集成设计；当前实现状态见专项合同"| JOURNAL
    BE -.->|"消费关系及运行时启用需核实"| TEXTGUARD
```

`erlang_migrate` 和 `erlang_pay` 没有连向 Backend：仓库独立存在不足以证明某个 Backend 版本如何依赖、调用或启用它们。补充连线前应核对依赖声明、调用代码和部署配置。

## 图二：主要运行时拓扑

这张图表达 Backend README 与附件协议所描述的高层路径。它不是每种部署的完整网络拓扑。

- 实线表示文档描述的主要路径。
- 虚线表示可选、配置相关或需要按具体部署核实。
- 附件二进制通过经授权的客户端直传路径表示；不是经由 Backend 转发正文。
- RTC 仅表示可选集成，不推断媒体流或信令的精确路由。

```mermaid
flowchart TB
    APP["Flutter App<br/>iOS / Android / Desktop"]
    ADMIN["Admin Frontend"]
    EDGE["Nginx<br/>TLS / 反向代理"]
    BE["IMBoy Backend<br/>Erlang/OTP + Cowboy"]

    subgraph Data["数据与对象存储"]
        PG["PostgreSQL"]
        GARAGE["Garage S3"]
    end

    subgraph Optional["可选组件"]
        RTC["LiveKit / TURN"]
        PROM["Prometheus"]
        GRAFANA["Grafana"]
    end

    APP -->|"HTTPS / WSS"| EDGE
    ADMIN -->|"HTTPS"| EDGE
    EDGE --> BE

    BE -->|"业务数据与查询"| PG

    APP -->|"上传/下载授权控制请求"| BE
    APP <-->|"授权后的 S3 直传 / 直取"| GARAGE
    BE -.->|"签发或校验对象访问授权"| GARAGE

    BE -.->|"RTC 集成；具体信令与媒体路径按部署核实"| RTC
    PROM -.->|"抓取已暴露的指标"| BE
    GRAFANA -->|"查询指标"| PROM
```

### 图二的解读限制

- Backend README 描述 PostgreSQL 持久化、Garage S3 附件直传，以及经 Nginx 提供 API/Admin 的高层部署结构。
- 附件直传协议规定客户端可使用短期授权描述符直接访问 S3；Backend 负责业务授权控制面，不代理附件正文。具体下载和退役策略应以当前附件合同为准。
- 本图没有把客服 SSE 标为 Admin 的通用协议；SSE 只适用于相关实时链路。
- LiveKit/TURN 可按部署选择启用，但本图不声明所有 RTC 信令或媒体流都经过 Backend。
- Prometheus/Grafana 是否启动取决于部署配置；本图只表达指标采集与查询的高层关系。

## 图三：Journal 集成状态与责任边界

此图把**当前 Backend 消息写入路径**和**Journal 目标集成路径**分开。Backend 仓库中的 Journal 集成合同标为“设计基线；未实现”；当前 C2C 调用链复核也指出消息写入尚未调用 Journal writer。因此，虚线部分是目标设计，不是已完成的运行时链路。

```mermaid
flowchart LR
    CLIENT["客户端"]
    BACKEND["IMBoy Backend<br/>授权、业务规则与事件处理"]
    PG["PostgreSQL<br/>当前消息写入与业务数据"]
    JOURNAL["imboy-journal<br/>Ra WAL 与复制日志"]
    PROJECTOR["Projector<br/>目标消费者角色"]
    PGPROJ["PostgreSQL<br/>目标异步投影"]

    CLIENT -->|"业务请求"| BACKEND
    BACKEND -->|"当前 C2C 写入路径"| PG

    BACKEND -.->|"目标：durable append；集成尚未完成"| JOURNAL
    JOURNAL -.->|"目标：按分区读取与 checkpoint"| PROJECTOR
    PROJECTOR -.->|"目标：幂等业务投影"| PGPROJ
```

### 当前状态与语义

- **当前路径**：Journal 集成合同记录，当前 C2C 写入仍走 PostgreSQL staging/sequence 调用，且未调用 Journal writer。
- **目标路径**：Backend 先完成授权和事件规范化，再向 Journal durable append；已提交事件由消费者投递或投影。
- **Projector**：图中表示逻辑消费者角色，不据此推断其为独立服务或当前已运行。
- **PostgreSQL 投影**：Journal 合同要求业务投影与 PostgreSQL projector cursor 在同一 PostgreSQL 事务中提交；Journal retention checkpoint 在该事务成功后推进。详细故障语义见专项合同。
- **ACK 不能混为一谈**：Journal durable ACK、实时投递成功和 PostgreSQL 投影进度分别代表不同状态。
- **完整接入状态**：不能由 Journal 库已实现或集成方案已编写，推断为所有 WebSocket 业务事件都已迁移。应以 Backend/Journal 当前提交、配置和集成验收为准。

## 仓库职责速查

| 类别 | 仓库/组件 | 职责边界 |
|---|---|---|
| 核心产品 | `imboy` | Backend、REST/WebSocket、业务逻辑、数据库访问和部署 |
| 核心产品 | `imboy-flutter` | Flutter 用户端、本地数据和设备集成 |
| 核心产品 | `imboy-admin-frontend` | 管理后台及相关客服界面和 Widget 资产 |
| 独立基础设施 | `imboy-journal` | Ra 事件日志；Backend 集成状态见图三及专项合同 |
| 独立基础设施 | `geo_regions` | 地区数据 SDK；按其自身消费契约使用 |
| 独立基础设施 | `erlang_migrate` | 数据库迁移库；调用方维护迁移内容和现场执行策略 |
| 独立基础设施 | `erlang_pay` | 支付网关库；调用方维护订单、幂等、入账和对账 |
| 独立基础设施 | `imboy-textguard` | HTTP/gRPC 文本检测服务；业务审核决策仍由调用方负责 |

## 权威文档与维护规则

- Backend 快速部署图与本地栈：[Backend README](../../README.md)
- Backend 内部分层：[后端架构总览](./overview.md)
- Journal 集成状态、目标合同和阻塞项：[IMBoy Journal 集成合同](./imboy-journal-integration-contract.md)
- API 与协议：[API README](../../api/README.md)
- 附件直传：[direct-v1 附件直传协议](./attachment-direct-transfer-v1-protocol.md)

本文只维护跨仓职责、边界及权威文档入口，不复制 Backend 分层、附件协议或 Journal 的详细持久化合同。修改组件状态时，应先更新对应领域真源，再复核本概览中的摘要和图示。
