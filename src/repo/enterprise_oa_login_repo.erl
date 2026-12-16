-module(enterprise_oa_login_repo).
-moduledoc "Inbound OA login ticket persistence; all operations use the caller's transaction.".
-export([
    issue_tx/6,
    issue_system_tx/6,
    lock_tx/3,
    pending_tx/4,
    consume_tx/2,
    authority_tx/3,
    authority_system_tx/4,
    person_tx/3,
    person_system_tx/3,
    human_tx/2,
    device_tx/4,
    web_device_tx/4,
    epoch_tx/2
]).

issue_tx(C, Digest, App, Cred, External, {Intent, Challenge}) ->
    one(
        elib_pg:query(
            C,
            <<
                "INSERT INTO enterprise_oa_login_ticket "
                "(digest,application_id,credential_id,external_user_id,intent,challenge) "
                "VALUES($1,$2,$3,$4,$5,$6) RETURNING expires_at"
            >>,
            [Digest, App, Cred, External, Intent, Challenge]
        )
    ).

lock_tx(C, Digest, Stage) ->
    one(
        elib_pg:query(
            C,
            <<
                "SELECT * FROM enterprise_oa_login_ticket WHERE digest=$1 "
                "AND stage=$2 AND expires_at>clock_timestamp() FOR UPDATE"
            >>,
            [Digest, Stage]
        )
    ).

pending_tx(C, Old, New, Did) ->
    one(
        elib_pg:query(
            C,
            <<
                "UPDATE enterprise_oa_login_ticket SET digest=$2,stage='pending',device_id=$3,"
                " expires_at=clock_timestamp()+interval '5 minutes' "
                "WHERE digest=$1 AND stage='issued' AND expires_at>clock_timestamp() RETURNING expires_at"
            >>,
            [Old, New, Did]
        )
    ).

consume_tx(C, Digest) ->
    one(
        elib_pg:query(
            C,
            <<
                "UPDATE enterprise_oa_login_ticket SET stage='consumed' "
                "WHERE digest=$1 AND stage<>'consumed' AND expires_at>clock_timestamp() RETURNING digest"
            >>,
            [Digest]
        )
    ).

%% IMBOY_Internal_API_ROOT R05b/R07：INT-44 系统腿签发——票据凭
%% (integration_system_id, integration_key_id) 落位，并冻结 binding
%% 决议的 organization_id（exchange 重校与审计锚点）。App 臂逐字保留。
issue_system_tx(C, Digest, SysId, KeyId, Org, {External, Intent, Challenge}) ->
    one(
        elib_pg:query(
            C,
            <<
                "INSERT INTO enterprise_oa_login_ticket "
                "(digest,integration_system_id,integration_key_id,organization_id,"
                "external_user_id,intent,challenge) "
                "VALUES($1,$2,$3,$4,$5,$6,$7) RETURNING expires_at"
            >>,
            [Digest, SysId, KeyId, Org, External, Intent, Challenge]
        )
    ).

%% Recheck issuer lifecycle under transaction locks.
authority_tx(C, App, Cred) ->
    one(
        elib_pg:query(
            C,
            <<
                "SELECT a.organization_id,a.application_key FROM enterprise_application a "
                "JOIN enterprise_application_credential c ON c.application_id=a.id "
                "WHERE a.id=$1 AND c.id=$2 AND a.status='active' AND c.status='active' "
                "AND (c.expires_at IS NULL OR c.expires_at>clock_timestamp()) "
                "FOR UPDATE OF a FOR SHARE OF c"
            >>,
            [App, Cred]
        )
    ).

%% IMBOY_Internal_API_ROOT R05b/R07：系统票据签发方在环校验（系统
%% active + key active + binding 可用且 pinned 到签发时冻结的 org）。
authority_system_tx(C, SysId, KeyId, Org) ->
    case
        elib_pg:query(
            C,
            <<
                "SELECT b.organization_id FROM enterprise_integration_system s "
                "JOIN enterprise_integration_access_key c ON c.integration_system_id=s.id "
                "JOIN enterprise_integration_org_binding b ON b.system_id=s.id "
                "WHERE s.id=$1 AND c.id=$2 AND b.organization_id=$3 "
                "AND s.status='active' AND c.status='active' "
                "AND (c.expires_at IS NULL OR c.expires_at>clock_timestamp()) "
                "AND b.enabled AND b.revoked_at IS NULL AND b.organization_id IS NOT NULL "
                "AND (b.authorization_expires_at IS NULL OR b.authorization_expires_at>clock_timestamp()) "
                "FOR UPDATE OF s FOR SHARE OF c, b"
            >>,
            [SysId, KeyId, Org]
        )
    of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, invalid_credential};
        {error, Reason} -> {error, Reason}
    end.

%% IMBOY_Internal_API_ROOT R05b/R07：系统源 person 解析（FOR UPDATE
%% 与 App 臂同锁序）。
person_system_tx(C, SysId, External) ->
    elib_pg:query(
        C,
        <<
            "SELECT user_id,status,binding_retired FROM enterprise_source_person "
            "WHERE integration_system_id=$1 AND external_user_id=$2 FOR UPDATE"
        >>,
        [SysId, External]
    ).

person_tx(C, App, External) ->
    elib_pg:query(
        C,
        <<
            "SELECT user_id,status,binding_retired FROM enterprise_source_person "
            "WHERE application_id=$1 AND external_user_id=$2 FOR UPDATE"
        >>,
        [App, External]
    ).

human_tx(C, Uid) ->
    one(
        elib_pg:query(
            C,
            <<
                "SELECT id,account,nickname,email,mobile,avatar,gender,region,sign,status "
                "FROM \"user\" WHERE id=$1 AND account_type=0 AND status=1 FOR SHARE"
            >>,
            [Uid]
        )
    ).

device_tx(C, Uid, Did, Device) ->
    one(
        elib_pg:query(
            C,
            <<
                "INSERT INTO user_device "
                "(id,user_id,device_id,device_type,device_name,device_vsn,status,login_count) "
                "VALUES($1,$2,$3,$4,$5,$6,1,1) ON CONFLICT(user_id,device_id) DO UPDATE SET "
                "login_count=user_device.login_count+1,last_login_at=clock_timestamp() "
                "WHERE user_device.status=1 RETURNING id"
            >>,
            [
                elib_tsid:generate(user_device),
                Uid,
                Did,
                maps:get(<<"cos">>, Device, <<>>),
                maps:get(<<"dname">>, Device, <<>>),
                maps:get(<<"dvsn">>, Device, <<>>)
            ]
        )
    ).

%% FIND-FL08-3：Web Human 交换/注册路径的设备腿。与 device_tx 同形，但
%% device_type 由服务端钉死 'web'（信任客户端自报 cos 仅作分流，不落库），
%% 且 ON CONFLICT 仅在既有行本就是活跃 web 行时收敛（跨面复用 did 或停用
%% 行一律空返回 → invalid_session fail-closed，票据不消费、可整轮重试）。
web_device_tx(C, Uid, Did, Device) ->
    case
        elib_pg:query(
            C,
            <<
                "INSERT INTO user_device "
                "(id,user_id,device_id,device_type,device_name,device_vsn,status,login_count) "
                "VALUES($1,$2,$3,'web',$4,$5,1,1) "
                "ON CONFLICT(user_id,device_id) DO UPDATE SET "
                "login_count=user_device.login_count+1,last_login_at=clock_timestamp() "
                "WHERE user_device.status=1 AND user_device.device_type='web' "
                "RETURNING id"
            >>,
            [
                elib_tsid:generate(user_device),
                Uid,
                Did,
                maps:get(<<"dname">>, Device, <<>>),
                maps:get(<<"dvsn">>, Device, <<>>)
            ]
        )
    of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, invalid_session};
        {error, Reason} -> {error, Reason}
    end.

epoch_tx(C, Uid) ->
    case
        elib_pg:execute(
            C,
            <<
                "INSERT INTO user_auth_epoch(user_id,epoch,updated_at) "
                "VALUES($1,1,CURRENT_TIMESTAMP) ON CONFLICT(user_id) DO NOTHING"
            >>,
            [Uid]
        )
    of
        {ok, _} ->
            one(
                elib_pg:query(
                    C, <<"SELECT epoch FROM user_auth_epoch WHERE user_id=$1 FOR SHARE">>, [Uid]
                )
            );
        Error ->
            Error
    end.

one({ok, [Row]}) -> {ok, Row};
one({ok, []}) -> {error, invalid_ticket};
one({error, Reason}) -> {error, Reason}.
