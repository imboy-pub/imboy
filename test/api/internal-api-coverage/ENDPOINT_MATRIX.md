# ENDPOINT_MATRIX — 58 正式内部 API（代码事实导出 @ cc76d61e4 + b029ec423）

> 真源：`enterprise_internal_routes:routes/0`（beam 直读）× `imboy_router.erl` 接线块 × `api/internal/v1/manifest.yaml` resource 描述。
> domain 缺省 application；org_policy 缺省 binding； cowboy path 形如 `:name` 对应冻结表 `{name}` 占位段。

| API | Method | Path | Cowboy Path | Handler | Action | Domain | OrgPolicy | Idempotency | RateBucket | SenderMode | Resource(manifest) |
|---|---|---|---|---|---|---|---|---|---|---|---|
| INT-01 | GET | `/api/internal/v1/application` | `/api/internal/v1/application` | enterprise_application_handler | self_info | application | binding | not_required | internal_read | none |  |
| INT-30 | GET | `/api/internal/v1/channels` | `/api/internal/v1/channels` | enterprise_channel_handler | channels | application | binding | not_required | internal_read | none |  |
| INT-40 | POST | `/api/internal/v1/channels` | `/api/internal/v1/channels` | enterprise_channel_handler | channels | application | binding | required | internal_write | none |  |
| INT-42 | DELETE | `/api/internal/v1/channels/{channel_id}` | `/api/internal/v1/channels/:channel_id` | enterprise_channel_handler | channel | application | binding | required | internal_write | none |  |
| INT-31 | GET | `/api/internal/v1/channels/{channel_id}` | `/api/internal/v1/channels/:channel_id` | enterprise_channel_handler | channel | application | binding | not_required | internal_read | none |  |
| INT-41 | PATCH | `/api/internal/v1/channels/{channel_id}` | `/api/internal/v1/channels/:channel_id` | enterprise_channel_handler | channel | application | binding | required | internal_write | none |  |
| INT-50 | POST | `/api/internal/v1/channels/{channel_id}/messages` | `/api/internal/v1/channels/:channel_id/messages` | enterprise_message_handler | channel | application_and_integration | binding | required | internal_write | application_human |  |
| INT-56 | POST | `/api/internal/v1/conversations/{conversation_id}/notifications` | `/api/internal/v1/conversations/:conversation_id/notifications` | enterprise_notification_handler | notifications | integration_system | binding | required | internal_write | none |  |
| INT-33 | GET | `/api/internal/v1/customer-service/seats` | `/api/internal/v1/customer-service/seats` | enterprise_cs_seat_handler | seats | application | binding | not_required | internal_read | none |  |
| INT-35 | POST | `/api/internal/v1/customer-service/seats` | `/api/internal/v1/customer-service/seats` | enterprise_cs_seat_handler | seats | application | binding | required | internal_write | none |  |
| INT-34 | GET | `/api/internal/v1/customer-service/seats/{business_identity_id}` | `/api/internal/v1/customer-service/seats/:business_identity_id` | enterprise_cs_seat_handler | seat | application | binding | not_required | internal_read | none |  |
| INT-36 | PATCH | `/api/internal/v1/customer-service/seats/{business_identity_id}` | `/api/internal/v1/customer-service/seats/:business_identity_id` | enterprise_cs_seat_handler | seat | application | binding | required | internal_write | none |  |
| INT-46 | GET | `/api/internal/v1/directory/departments` | `/api/internal/v1/directory/departments` | enterprise_directory_handler | departments | application_and_integration | binding | not_required | internal_read | none |  |
| INT-48 | GET | `/api/internal/v1/directory/memberships` | `/api/internal/v1/directory/memberships` | enterprise_directory_member_handler |  | application_and_integration | binding | not_required | internal_read | none |  |
| INT-49 | PATCH | `/api/internal/v1/directory/memberships` | `/api/internal/v1/directory/memberships` | enterprise_directory_member_handler |  | application_and_integration | binding | required | internal_write | none |  |
| INT-45 | GET | `/api/internal/v1/directory/organizations` | `/api/internal/v1/directory/organizations` | enterprise_directory_handler | organizations | application_and_integration | binding | not_required | internal_read | none |  |
| INT-47 | GET | `/api/internal/v1/directory/persons` | `/api/internal/v1/directory/persons` | enterprise_directory_handler | persons | application_and_integration | binding | not_required | internal_read | none |  |
| INT-43 | POST | `/api/internal/v1/directory/sync` | `/api/internal/v1/directory/sync` | enterprise_directory_handler | sync | application_and_integration | bootstrap | required | internal_write | none |  |
| INT-57 | POST | `/api/internal/v1/directory/persons/provision` | `/api/internal/v1/directory/persons/provision` | enterprise_directory_handler | provision | integration_system | binding | required | internal_write | none | OA zero-touch batch person provisioning (match-or-create iPhone account + claim + projection) |
| INT-17 | POST | `/api/internal/v1/directory/users` | `/api/internal/v1/directory/users` | enterprise_directory_handler | users | application | binding | not_required | internal_read | none |  |
| INT-08 | POST | `/api/internal/v1/files/confirm` | `/api/internal/v1/files/confirm` | enterprise_asset_handler | confirm | application | binding | required | internal_write | none |  |
| INT-22 | POST | `/api/internal/v1/files/governance` | `/api/internal/v1/files/governance` | enterprise_asset_handler | governance | application | binding | required | internal_write | none |  |
| INT-07 | POST | `/api/internal/v1/files/presign` | `/api/internal/v1/files/presign` | enterprise_asset_handler | presign | application | binding | required | internal_write | none |  |
| INT-11 | POST | `/api/internal/v1/friend-requests` | `/api/internal/v1/friend-requests` | enterprise_friend_request_handler | create | application | binding | required | internal_write | human |  |
| INT-26 | GET | `/api/internal/v1/groups` | `/api/internal/v1/groups` | enterprise_group_handler | create | application | binding | not_required | internal_read | none |  |
| INT-04 | POST | `/api/internal/v1/groups` | `/api/internal/v1/groups` | enterprise_group_handler | create | application_and_integration | binding | required | internal_write | none |  |
| INT-21 | DELETE | `/api/internal/v1/groups/{group_id}` | `/api/internal/v1/groups/:group_id` | enterprise_group_handler | group | application | binding | required | internal_write | none |  |
| INT-18 | GET | `/api/internal/v1/groups/{group_id}` | `/api/internal/v1/groups/:group_id` | enterprise_group_handler | group | application | binding | not_required | internal_read | none |  |
| INT-19 | PATCH | `/api/internal/v1/groups/{group_id}` | `/api/internal/v1/groups/:group_id` | enterprise_group_handler | group | application | binding | required | internal_write | none |  |
| INT-06 | DELETE | `/api/internal/v1/groups/{group_id}/members` | `/api/internal/v1/groups/:group_id/members` | enterprise_group_handler | members | application_and_integration | binding | required | internal_write | none |  |
| INT-27 | GET | `/api/internal/v1/groups/{group_id}/members` | `/api/internal/v1/groups/:group_id/members` | enterprise_group_handler | members | application | binding | not_required | internal_read | none |  |
| INT-05 | PUT | `/api/internal/v1/groups/{group_id}/members` | `/api/internal/v1/groups/:group_id/members` | enterprise_group_handler | members | application_and_integration | binding | required | internal_write | none |  |
| INT-20 | PUT | `/api/internal/v1/groups/{group_id}/members/roles` | `/api/internal/v1/groups/:group_id/members/roles` | enterprise_group_handler | member_roles | application_and_integration | binding | required | internal_write | none |  |
| INT-10 | POST | `/api/internal/v1/groups/{group_id}/messages` | `/api/internal/v1/groups/:group_id/messages` | enterprise_message_handler | group | application_and_integration | binding | required | internal_write | application_human |  |
| INT-15 | DELETE | `/api/internal/v1/identity-mappings` | `/api/internal/v1/identity-mappings` | enterprise_identity_handler | mappings | application_and_integration | binding | required | internal_write | none |  |
| INT-02 | PUT | `/api/internal/v1/identity-mappings` | `/api/internal/v1/identity-mappings` | enterprise_identity_handler | mappings | application_and_integration | binding | required | internal_write | none |  |
| INT-16 | POST | `/api/internal/v1/identity-mappings/directory` | `/api/internal/v1/identity-mappings/directory` | enterprise_directory_handler | mappings | application_and_integration | binding | not_required | internal_read | none |  |
| INT-03 | POST | `/api/internal/v1/identity-mappings/resolve` | `/api/internal/v1/identity-mappings/resolve` | enterprise_identity_handler | resolve | application_and_integration | binding | not_required | internal_read | none |  |
| INT-51 | POST | `/api/internal/v1/integration/bindings` | `/api/internal/v1/integration/bindings` | enterprise_internal_integration_handler |  | integration_system | none | required | internal_write | none |  |
| INT-52 | PUT | `/api/internal/v1/integration/webhook` | `/api/internal/v1/integration/webhook` | enterprise_webhook_system_handler | configure | integration_system | binding | required | internal_write | none |  |
| INT-53 | GET | `/api/internal/v1/integration/webhook/deliveries` | `/api/internal/v1/integration/webhook/deliveries` | enterprise_webhook_system_handler | deliveries | integration_system | binding | not_required | internal_read | none |  |
| INT-54 | POST | `/api/internal/v1/integration/webhook/deliveries/{delivery_id}/replay` | `/api/internal/v1/integration/webhook/deliveries/:delivery_id/replay` | enterprise_webhook_system_handler | replay | integration_system | binding | required | internal_write | none |  |
| INT-55 | POST | `/api/internal/v1/integration/webhook/test-delivery` | `/api/internal/v1/integration/webhook/test-delivery` | enterprise_webhook_system_handler | test_delivery | integration_system | binding | required | internal_write | none |  |
| INT-09 | POST | `/api/internal/v1/messages/direct` | `/api/internal/v1/messages/direct` | enterprise_message_handler | direct | application_and_integration | binding | required | internal_write | application_human |  |
| INT-44 | POST | `/api/internal/v1/oa/login/tickets` | `/api/internal/v1/oa/login/tickets` | enterprise_oa_login_handler | issue | application | binding | not_required | internal_sso | none | inbound login proof, PKCE S256, single use, 60 second TTL
    actor: application
    idempotency: not_required
    rate: internal_sso
    sender_mode: none

  - id: INT-01
    method: GET
    path: /api/internal/v1/application
    resource: application self (org/app/status/credentials, authentication=hmac)
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none
  - id: GI-31
    method: POST
    path: /api/internal/v1/sso/login/tickets
    resource: SSO login ticket issue (single-use artifact; ADR-09 assertion exchange entry)
    actor: integration system (ibs_ HMAC)
    idempotency: not_required
    rate: internal_sso
    sender_mode: none
    sender_constraints: single-use ticket artifact (INT-44 semantics); domain dual (application and integration)
    resource_constraints: assertion signature + aud registry + nonce split-key (BE10 contract)

  - id: INT-02
    method: PUT
    path: /api/internal/v1/identity-mappings
    resource: enterprise_external_identity (bind external_user_id <-> active member)
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-03
    method: POST
    path: /api/internal/v1/identity-mappings/resolve
    resource: mapping lookup by external_user_id batch; NO full export
    actor: application
    idempotency: not_required  # pure query over POST body
    rate: internal_read
    sender_mode: none

  - id: INT-04
    method: POST
    path: /api/internal/v1/groups
    resource: workspace enterprise group; members via external_user_id
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: domain dual (application and integration; BE15-c1 flip; ibs_ org via SD-01 binding)

  - id: INT-05
    method: PUT
    path: /api/internal/v1/groups/{group_id}/members
    resource: idempotent add of mapped members
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: domain dual (application and integration; BE15-c1 flip; ibs_ org via SD-01 binding)

  - id: INT-06
    method: DELETE
    path: /api/internal/v1/groups/{group_id}/members
    resource: idempotent remove; must not break owner invariant
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: domain dual (application and integration; BE15-c1 flip; ibs_ org via SD-01 binding)

  - id: INT-07
    method: POST
    path: /api/internal/v1/files/presign
    resource: enterprise asset short-lived upload URL
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-08
    method: POST
    path: /api/internal/v1/files/confirm
    resource: HEAD/size/hash/scope verified confirm
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-09
    method: POST
    path: /api/internal/v1/messages/direct
    resource: enterprise hosted direct message/file; NON-E2EE
    actor: application (audit actor even in human sender_mode)
    idempotency: required
    rate: internal_write
    sender_mode: application|human
    sender_constraints: same-org + mapped + active + workspace-authorized Human only
    persistence: sender_kind, sender_user_id, origin_kind=enterprise_application, origin_application_id

  - id: INT-10
    method: POST
    path: /api/internal/v1/groups/{group_id}/messages
    resource: enterprise hosted group message/file; NON-E2EE
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: application|human
    sender_constraints: same as INT-09

  - id: INT-11
    method: POST
    path: /api/internal/v1/friend-requests
    resource: friend request creation ONLY; accept/reject done by receiving Human in existing flow
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: human  # on behalf of mapped Human sender
    forbidden: auto-accept, auto-confirm, delete, list-all-friends

  - id: INT-12
    method: PUT
    path: /api/internal/v1/webhook
    resource: configure/rotate/disable own endpoint + subscriptions
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none
    events_whitelist: [message.enterprise.accepted, message.enterprise.failed, group.member.changed, file.confirmed]

  - id: INT-13
    method: POST
    path: /api/internal/v1/webhook/deliveries/{delivery_id}/replay
    resource: replay own delivery; new delivery id, original event id preserved
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-14
    method: POST
    path: /api/internal/v1/oa/sso/exchange
    resource: atomic single-use consumption of one-time code (CAS)
    actor: application
    idempotency: single_use_code  # replay of consumed code => reject, not replay-response
    rate: internal_sso
    sender_mode: none
    code_binding: org/app/user/redirect_uri/nonce; only digest stored

  - id: HUMAN-SSO-01  # human-side counterpart, NOT application credential
    method: POST
    path: /api/v1/oa/sso/code
    resource: 60s opaque one-time code issuance for OA SSO
    actor: human_user
    idempotency: not_required
    rate: internal_sso
    sender_mode: none

  # ---- FULL-02 新增（A0 接线，stage=FULL）。token 只落 0/1，数值真源在
  #      config/sys.config.example 的 imboy.enterprise_internal_rate_limits。----
  - id: INT-15
    method: DELETE
    path: /api/internal/v1/identity-mappings
    resource: revoke external identity mapping (soft revoke; no physical delete)
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-16
    method: POST
    path: /api/internal/v1/identity-mappings/directory
    resource: bounded cursor directory over mappings; NO unbounded export
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-17
    method: POST
    path: /api/internal/v1/directory/users
    resource: bounded cursor directory over member identities; NO unbounded export
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-18
    method: GET
    path: /api/internal/v1/groups/{group_id}
    resource: enterprise group detail
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-19
    method: PATCH
    path: /api/internal/v1/groups/{group_id}
    resource: enterprise group update
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-20
    method: PUT
    path: /api/internal/v1/groups/{group_id}/members/roles
    resource: enterprise group member roles
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: domain dual (application and integration; BE15-c1 flip; ibs_ org via SD-01 binding)

  - id: INT-21
    method: DELETE
    path: /api/internal/v1/groups/{group_id}
    resource: enterprise group archive
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-22
    method: POST
    path: /api/internal/v1/files/governance
    resource: enterprise asset retention/hold/purge governance
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none
  - id: INT-23
    method: GET
    path: /api/internal/v1/webhook/deliveries
    resource: delivery list + health summary; NO payload / NO secret in response
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  # ---- V2.1 只读扩面（2026-09-24，run ent-org-internal-v21-20260923T110542Z-929b7d41）。
  #      INT-24..31；全部 GET 只读、Idempotency-Key 不要求、限流桶 internal_read。----
  - id: INT-24
    method: GET
    path: /api/internal/v1/workspaces
    resource: workspace keyset list (archived invisible)
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-25
    method: GET
    path: /api/internal/v1/workspaces/{workspace_id}
    resource: workspace detail (path W boundary)
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-26
    method: GET
    path: /api/internal/v1/groups
    resource: enterprise group keyset list
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-27
    method: GET
    path: /api/internal/v1/groups/{group_id}/members
    resource: enterprise group member keyset list (group W boundary)
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-28
    method: GET
    path: /api/internal/v1/projects
    resource: enterprise project keyset list
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-29
    method: GET
    path: /api/internal/v1/projects/{project_id}
    resource: enterprise project detail
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-30
    method: GET
    path: /api/internal/v1/channels
    resource: workspace channel keyset list
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-31
    method: GET
    path: /api/internal/v1/channels/{channel_id}
    resource: workspace channel detail
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-32
    method: POST
    path: /api/internal/v1/webhook/test-delivery
    resource: synthetic webhook.ping delivery to current endpoint (connectivity test)
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-33
    method: GET
    path: /api/internal/v1/customer-service/seats
    resource: org seat list
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-34
    method: GET
    path: /api/internal/v1/customer-service/seats/{business_identity_id}
    resource: org seat detail
    actor: application
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-35
    method: POST
    path: /api/internal/v1/customer-service/seats
    resource: org seat create
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-36
    method: PATCH
    path: /api/internal/v1/customer-service/seats/{business_identity_id}
    resource: org seat update
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-37
    method: POST
    path: /api/internal/v1/workspaces
    resource: workspace
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none
  - id: INT-38
    method: PATCH
    path: /api/internal/v1/workspaces/{workspace_id}
    resource: workspace
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none
  - id: INT-39
    method: DELETE
    path: /api/internal/v1/workspaces/{workspace_id}
    resource: workspace
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-40
    method: POST
    path: /api/internal/v1/channels
    resource: channel
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-41
    method: PATCH
    path: /api/internal/v1/channels/{channel_id}
    resource: channel
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-42
    method: DELETE
    path: /api/internal/v1/channels/{channel_id}
    resource: channel
    actor: application
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-43
    method: POST
    path: /api/internal/v1/directory/sync
    resource: directory
    actor: application | integration system (ibs_ HMAC)
    idempotency: required
    rate: internal_write
    sender_mode: none


  - id: INT-45
    method: GET
    path: /api/internal/v1/directory/organizations
    resource: source organizations reconciliation
    actor: application | integration system (ibs_ HMAC)
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-46
    method: GET
    path: /api/internal/v1/directory/departments
    resource: source departments reconciliation
    actor: application | integration system (ibs_ HMAC)
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-47
    method: GET
    path: /api/internal/v1/directory/persons
    resource: source persons reconciliation
    actor: application | integration system (ibs_ HMAC)
    idempotency: not_required
    rate: internal_read
    sender_mode: none
  - id: INT-48
    method: GET
    path: /api/internal/v1/directory/memberships
    resource: source managed organization member
    actor: application | integration system (ibs_ HMAC)
    idempotency: not_required
    rate: internal_read
    sender_mode: none

  - id: INT-49
    method: PATCH
    path: /api/internal/v1/directory/memberships
    resource: source managed organization member
    actor: application | integration system (ibs_ HMAC)
    idempotency: required
    rate: internal_write
    sender_mode: none

  - id: INT-50
    method: POST
    path: /api/internal/v1/channels/{channel_id}/messages
    resource: enterprise hosted Workspace channel message; NON-E2EE
    actor: application (audit actor even in human sender_mode)
    idempotency: required
    rate: internal_write
    sender_mode: application|human
    sender_constraints: active application principal; human additionally requires active source mapping, member and channel subscription
    resource_constraints: matching organization attribution; scope=workspace; active channel and Workspace

  - id: INT-51
    method: POST
    path: /api/internal/v1/integration/bindings
    resource: integration system self-service binding replay (idempotent replay of binding intake)
    actor: integration system (ibs_ HMAC)
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: active integration system (BE03 auth gate); binding pair (system, external org) proven by digest
    resource_constraints: same-statement org attribution; replay window by idempotency key
  - id: INT-52
    method: PUT
    path: /api/internal/v1/integration/webhook
    resource: integration system webhook endpoint self-configuration (upsert, F-4 new path family)
    actor: integration system (ibs_ HMAC)
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: active integration system (BE03 auth gate)
    resource_constraints: (organization, system) unique live config; secret_once disclosed only on create/rotate
  - id: INT-53
    method: GET
    path: /api/internal/v1/integration/webhook/deliveries
    resource: integration system webhook delivery list (CURSOR-V2 keyset, system family)
    actor: integration system (ibs_ HMAC)
    idempotency: not_required
    rate: internal_read
    sender_mode: none
    sender_constraints: active integration system (BE03 auth gate)
    resource_constraints: (organization, system) attribution double-column filter
  - id: INT-54
    method: POST
    path: /api/internal/v1/integration/webhook/deliveries/{delivery_id}/replay
    resource: integration system webhook delivery replay (system leg, shared inflight arbiter)
    actor: integration system (ibs_ HMAC)
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: active integration system (BE03 auth gate)
    resource_constraints: ownership dual-proof (owner column plus esys prefix reverse)
  - id: INT-55
    method: POST
    path: /api/internal/v1/integration/webhook/test-delivery
    resource: integration system webhook test delivery (webhook.ping synthetic event)
    actor: integration system (ibs_ HMAC)
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: active integration system (BE03 auth gate)
    resource_constraints: endpoint configured and enabled; SSRF pin snapshot
  - id: INT-56
    method: POST
    path: /api/internal/v1/conversations/{conversation_id}/notifications
    resource: system automatic notification into customer-service conversation (ADR-07 gate = only legal entry)
    actor: integration system (ibs_ HMAC)
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: zero identity fields (sender from BE03 Ctx); display family fields rejected INV-5
    resource_constraints: ADR-07 gate predicate status<>'closed' verbatim (first read-only SELECT, zero side effects on rejection)

  - id: INT-57
    method: POST
    path: /api/internal/v1/directory/persons/provision
    resource: OA zero-touch batch person provisioning (match-or-create iPhone account + claim + projection)
    actor: integration system (ibs_ HMAC)
    idempotency: required
    rate: internal_write
    sender_mode: none
    sender_constraints: active integration system (BE03 auth gate); body persons 1..100 exact-key objects
    resource_constraints: org binding resolved by header; person must be previously synced by INT-43; whole-batch single TX; no owner writes (owner stays pending_claim)

stable_error_codes: [invalid_request, invalid_credential, credential_expired,
  application_disabled, integration_system_disabled, organization_disabled,
  resource_not_found, identity_not_mapped,
  organization_boundary_violation, idempotency_conflict, rate_limited,
  security_gate_closed, internal_error, version_conflict, resource_conflict,
  seat_limit_exceeded, cs_session_required]

mechanical_assertions:  # re-runnable script: control/assert_manifest.sh
  - name: open_v1_production_surface_zero
    check: grep -rn "open/v1" src/ config/ priv/ (excluding tests) => count == 0
    base_verdict: PASS (count=0 at BASE-00, HEAD 9f5a5fc6)
  - name: internal_routes_only_under_internal_v1
    check: all new application-credential routes must start /api/internal/v1/
  - name: credential_admin_isolation
    check: Application Credential vs /api/adm/* and /api/v1/* => 401/403 (negative tests, A2/A7 own) |
| INT-14 | POST | `/api/internal/v1/oa/sso/exchange` | `/api/internal/v1/oa/sso/exchange` | enterprise_oa_sso_exchange_handler | exchange | application | binding | single_use_code | internal_sso | none |  |
| INT-28 | GET | `/api/internal/v1/projects` | `/api/internal/v1/projects` | enterprise_project_handler | projects | application | binding | not_required | internal_read | none |  |
| INT-29 | GET | `/api/internal/v1/projects/{project_id}` | `/api/internal/v1/projects/:project_id` | enterprise_project_handler | project | application | binding | not_required | internal_read | none |  |
| GI-31 | POST | `/api/internal/v1/sso/login/tickets` | `/api/internal/v1/sso/login/tickets` | enterprise_sso_issue_handler | issue | application_and_integration | binding | not_required | internal_sso | none |  |
| INT-12 | PUT | `/api/internal/v1/webhook` | `/api/internal/v1/webhook` | enterprise_webhook_handler | configure | application | binding | required | internal_write | none |  |
| INT-23 | GET | `/api/internal/v1/webhook/deliveries` | `/api/internal/v1/webhook/deliveries` | enterprise_webhook_handler | deliveries | application | binding | not_required | internal_read | none |  |
| INT-13 | POST | `/api/internal/v1/webhook/deliveries/{delivery_id}/replay` | `/api/internal/v1/webhook/deliveries/:delivery_id/replay` | enterprise_webhook_handler | replay | application | binding | required | internal_write | none |  |
| INT-32 | POST | `/api/internal/v1/webhook/test-delivery` | `/api/internal/v1/webhook/test-delivery` | enterprise_webhook_handler | test_delivery | application | binding | required | internal_write | none |  |
| INT-24 | GET | `/api/internal/v1/workspaces` | `/api/internal/v1/workspaces` | enterprise_workspace_handler | workspaces | application | binding | not_required | internal_read | none |  |
| INT-37 | POST | `/api/internal/v1/workspaces` | `/api/internal/v1/workspaces` | enterprise_workspace_handler | workspaces | application | binding | required | internal_write | none |  |
| INT-39 | DELETE | `/api/internal/v1/workspaces/{workspace_id}` | `/api/internal/v1/workspaces/:workspace_id` | enterprise_workspace_handler | workspace | application | binding | required | internal_write | none |  |
| INT-25 | GET | `/api/internal/v1/workspaces/{workspace_id}` | `/api/internal/v1/workspaces/:workspace_id` | enterprise_workspace_handler | workspace | application | binding | not_required | internal_read | none |  |
| INT-38 | PATCH | `/api/internal/v1/workspaces/{workspace_id}` | `/api/internal/v1/workspaces/:workspace_id` | enterprise_workspace_handler | workspace | application | binding | required | internal_write | none |  |

合计: **57 operation / 42 cowboy 唯一 path**（wiring 测试断言 42 —— 见 CONTRACT_DRIFT 核查）

## 编号段语义

- 单次工件/单次码: INT-44、GI-31(not_required=自幂等)、INT-14(single_use_code)
- system 腿(domain=integration_system): INT-51..56（BE03/BE11）
- org_policy=none: INT-51；bootstrap: INT-43
- 双域(application_and_integration): GI-31、INT-02..06、09、10、15、16、20、43、45..50