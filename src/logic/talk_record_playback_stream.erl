-module(talk_record_playback_stream).
-moduledoc "回放字节流：JWT主体与票据绑定，HEAD只读元数据，Range仅读必要字节。".
-export([
    metadata/3,
    with_range/7,
    recheck/3,
    edge_target/1,
    presign_published_audio/2,
    mint_published_audio/2,
    mint_for_record/2
]).

metadata(Uid, Rid, Ticket) ->
    case recheck(Uid, Rid, Ticket) of
        ok ->
            %% no-backend-ffmpeg V1：读取权威 = assembly 已发布音频（客户端
            %% 直传成品附件，assemble job succeeded 锚），票据撤权/过期/软
            %% 删语义不变。
            case elib_pg:with_conn(fun(C) -> published_audio_tx(C, Rid) end) of
                {ok, Row} ->
                    {ok, #{
                        attachment_id => maps:get(<<"id">>, Row),
                        size => maps:get(<<"size">>, Row),
                        mime => <<"audio/aac">>
                    }};
                {error, _} ->
                    {error, playback_media_unavailable};
                Error ->
                    Error
            end;
        Error ->
            Error
    end.

published_audio_tx(C, Rid) ->
    Sql =
        <<
            "SELECT a.id, a.size, a.path, a.file_hash256, a.storage_driver,"
            " a.storage_namespace, a.storage_container, a.storage_physical_key,"
            " a.storage_locator_sha256"
            " FROM talk_record_assembly m"
            " JOIN attachment a ON a.id = m.audio_attachment_id"
            " JOIN talk_record_job j ON j.record_id = m.record_id"
            " AND j.kind='assemble' AND j.state='succeeded'"
            " WHERE m.record_id = $1 AND a.lifecycle_state='live'"
            " AND a.status=1 AND a.size>0"
        >>,
    case elib_pg:query(C, Sql, [Rid]) of
        {ok, [Row]} -> {ok, Row};
        _ -> {error, playback_media_unavailable}
    end.

with_range(Uid, Rid, Ticket, Aid, Offset, Length, Fun) ->
    case metadata(Uid, Rid, Ticket) of
        {ok, #{attachment_id := Aid}} ->
            with_published_range(Uid, Rid, Ticket, Offset, Length, Fun);
        {ok, _} ->
            {error, playback_media_unavailable};
        Error ->
            Error
    end.

with_published_range(Uid, Rid, Ticket, Offset, Length, Fun) ->
    case elib_pg:with_conn(fun(C) -> published_audio_tx(C, Rid) end) of
        {ok, Row} ->
            attachment_artifact_reader:with_range(Row, Offset, Length, fun(Source) ->
                case recheck(Uid, Rid, Ticket) of
                    ok -> Fun(Source);
                    Error -> Error
                end
            end);
        _ ->
            {error, playback_media_unavailable}
    end.

recheck(Uid, Rid, Ticket) ->
    case talk_record_grant_playback:verify_ticket(Ticket, Uid, Rid) of
        {ok, _} -> ok;
        Error -> Error
    end.

%% V3-18 P3 边缘承载：回放票据 → 一次性 presigned GET（BEAM 零字节）。
%% 边缘 authorize 回调无请求者上下文，以票据 claim（uid/rid）为主体重放
%% 完整 ACL（verify_ticket/3 绑定校验——撤权/过期/软删即拒），止于
%% attachment 元数据（零字节读），presign 交边缘流式。
edge_target(Ticket) ->
    case talk_record_grant_playback:verify_ticket(Ticket) of
        {ok, #{<<"uid">> := Uid, <<"rid">> := Rid}} ->
            case metadata(Uid, Rid, Ticket) of
                {ok, #{attachment_id := Aid}} ->
                    case presign_published_audio(Rid, Aid) of
                        {error, legacy_derived} ->
                            %% V3 TTL 封顶：派生工件 presign 120s（playback 域
                            %% 上限）；F5：兜底腿切客户端 endpoint 直签（不再
                            %% 经 attachment_edge_redirect 签内部 URL）。
                            case attachment_client_presign:presign_derived(Aid, 120) of
                                {ok, Url, _Exp} -> {ok, Url};
                                {error, _} = Error -> Error
                            end;
                        Result ->
                            Result
                    end;
                {ok, _} ->
                    {error, playback_media_unavailable};
                Error ->
                    Error
            end;
        _ ->
            {error, playback_ticket_invalid}
    end.

%% Playback permits only the confirmed direct winner already anchored to this record.
presign_published_audio(Rid, Aid) ->
    case published_audio_resolved(Rid, Aid) of
        {ok, Location, _Aid} ->
            %% V3 TTL 封顶：playback presign 120s（冻结矩阵上限）。
            attachment_storage_garage:presign_snapshot(Location, 120);
        {error, _} = Error ->
            Error
    end.

%% V3 下载直连：同一 winner 锚定链 → 客户端 endpoint 直签（120s）。
%% 返回 {ok, Url, ExpiresAt}。调用方必须已重验 ACL（票据 verify/recheck）。
mint_published_audio(Rid, Aid) ->
    mint_audio_client(Rid, Aid, 120).

%% @doc V3 下载直连（playback open 换载荷共用）：记录 → 已发布音频直签
%% URL（无需调用方预知 attachment id）。direct winner 优先；无 direct
%% 账本的历史派生工件走 attachment_client_presign:mint_derived
%% （fail-closed 非 garage）。返回 {ok, Url, ExpiresAt} | {error, _}。
mint_for_record(Rid, LegacyTtl) ->
    mint_audio_client(Rid, undefined, LegacyTtl).

mint_audio_client(Rid, AidFilter, LegacyTtl) ->
    case published_audio_resolved(Rid, AidFilter) of
        {ok, Location, _Aid} ->
            case attachment_client_presign:presign_frozen(Location, 120) of
                {ok, Url, ExpiresAt} -> {ok, Url, ExpiresAt};
                {error, _} -> {error, playback_media_unavailable}
            end;
        {error, legacy_derived} ->
            Aid =
                case AidFilter of
                    undefined ->
                        case elib_pg:with_conn(fun(C) -> published_audio_tx(C, Rid) end) of
                            {ok, #{<<"id">> := A}} -> A;
                            _ -> undefined
                        end;
                    A ->
                        A
                end,
            case Aid of
                undefined ->
                    {error, playback_media_unavailable};
                _ ->
                    case attachment_client_presign:mint_derived(Aid, LegacyTtl) of
                        {ok, #{<<"url">> := Url, <<"expires_at">> := ExpiresAt}} ->
                            {ok, Url, ExpiresAt};
                        _ ->
                            {error, playback_media_unavailable}
                    end
            end;
        {error, _} = Error ->
            Error
    end.

%% @doc 已发布音频的 garage 冻结位置解析（winner 锚定 + direct 账本复核；
%% AidFilter=undefined 不做 id 绑定校验；无 direct 账本的历史派生工件 →
%% {error, legacy_derived}）。
published_audio_resolved(Rid, AidFilter) ->
    case
        elib_pg:with_conn(fun(C) ->
            case published_audio_tx(C, Rid) of
                {ok, #{<<"id">> := RowAid, <<"path">> := Path} = Row} ->
                    case AidFilter =:= undefined orelse RowAid =:= AidFilter of
                        true ->
                            case attachment_repo:verify_direct_winner_tx(C, Path) of
                                ok -> {ok, Row};
                                {error, not_confirmed} -> direct_absence_tx(C, Path);
                                {error, _} = Error -> Error
                            end;
                        false ->
                            {error, playback_media_unavailable}
                    end;
                {ok, _} ->
                    {error, playback_media_unavailable};
                {error, _} = Error ->
                    Error
            end
        end)
    of
        {ok, #{<<"id">> := Aid, <<"path">> := Path} = Row} ->
            case attachment_storage:frozen_location(Path, Row) of
                {ok, #{driver := garage} = Location} ->
                    {ok, Location, Aid};
                _ ->
                    {error, historical_location_unverified}
            end;
        {error, _} = Error ->
            Error
    end.

%% A damaged direct ledger must never be treated as a legacy derived artifact.
direct_absence_tx(C, Path) ->
    case
        elib_pg:query(
            C,
            <<
                "SELECT EXISTS (SELECT 1 FROM attach_pending WHERE object_key=$1"
                " AND direct_state IS NOT NULL) AS direct"
            >>,
            [Path]
        )
    of
        {ok, [#{<<"direct">> := false}]} -> {error, legacy_derived};
        {ok, _} -> {error, not_confirmed};
        {error, _} = Error -> Error
    end.
