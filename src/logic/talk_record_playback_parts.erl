-module(talk_record_playback_parts).
-moduledoc "Authenticated playback of completed, confirmed source parts.".
-export([open/2, metadata/4, recheck/4, recheck_part/5, edge_target/2, mint_part/4]).

-define(AUD, <<"talk_record_playback_parts">>).
-define(PART_URL_TTL_SECONDS, 120).

open(Uid, Rid) ->
    case snapshot(Uid, Rid) of
        {ok, Acl, Hash, Parts} ->
            case secret() of
                {ok, Key} ->
                    Now = os:system_time(second),
                    Exp = Now + talk_record_grant_playback:ttl_seconds(),
                    Claims = #{
                        <<"aud">> => ?AUD,
                        <<"sub">> => ?AUD,
                        <<"uid">> => Uid,
                        <<"rid">> => Rid,
                        <<"acl">> => Acl,
                        <<"manifest">> => Hash,
                        <<"iat">> => Now,
                        <<"exp">> => Exp
                    },
                    Ticket = imboy_jwt:sign(Claims, Key),
                    case presigned_part_views(Uid, Rid, Ticket, Parts, Exp) of
                        {ok, Views, UrlExp} ->
                            {ok, #{
                                <<"record_id">> => integer_to_binary(Rid),
                                <<"expiry">> => UrlExp,
                                <<"expires_at">> => UrlExp,
                                <<"parts">> => Views
                            }};
                        {error, Reason} ->
                            {error, Reason}
                    end;
                Error ->
                    Error
            end;
        Error ->
            Error
    end.

%% V3（B01 §1/B08）：分片 URL 直签 presigned S3 GET（播放器直连，credentials
%% omit）。同源 ticket URL 的 GET 在 V3 只回 JSON 信封，不能再作为音频源。
%% 逐段复用 part_location（winner/legacy proof 重验）+ 120s 封顶 TTL；
%% 任一段签发失败 fail-closed，不下发不可播放的 URL。
presigned_part_views(Uid, Rid, Ticket, Parts, TicketExp) ->
    presigned_part_views(Uid, Rid, Ticket, Parts, TicketExp, []).

presigned_part_views(_Uid, _Rid, _Ticket, [], Exp, Acc) ->
    {ok, lists:reverse(Acc), Exp};
presigned_part_views(Uid, Rid, Ticket, [P | Rest], Exp, Acc) ->
    Seq = maps:get(<<"seq">>, P),
    case part_location(Uid, Rid, Ticket, Seq, P) of
        {ok, Location, _Size, _Hash} ->
            case attachment_client_presign:presign_frozen(Location, ?PART_URL_TTL_SECONDS) of
                {ok, Url, UrlExp} ->
                    View = #{
                        <<"seq">> => Seq,
                        <<"offset_ms">> => maps:get(<<"offset_ms">>, P),
                        <<"duration_ms">> => maps:get(<<"duration_ms">>, P),
                        <<"url">> => Url
                    },
                    presigned_part_views(
                        Uid, Rid, Ticket, Rest, min(Exp, UrlExp), [View | Acc]
                    );
                {error, _} ->
                    {error, playback_media_unavailable}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

metadata(Uid, Rid, Ticket, Seq) ->
    case verified(Uid, Rid, Ticket) of
        {ok, Parts} ->
            case [P || P <- Parts, maps:get(<<"seq">>, P) =:= Seq] of
                [P] -> {ok, P};
                _ -> {error, playback_media_unavailable}
            end;
        Error ->
            Error
    end.

recheck(Uid, Rid, Ticket, Seq) ->
    case metadata(Uid, Rid, Ticket, Seq) of
        {ok, P} ->
            case
                elib_pg:query(
                    <<
                        "SELECT id FROM attachment WHERE id=$1 AND size=$2 "
                        "AND lifecycle_state='live'"
                    >>,
                    [maps:get(<<"attachment_id">>, P), maps:get(<<"byte_size">>, P)]
                )
            of
                {ok, [_]} -> ok;
                _ -> {error, playback_media_unavailable}
            end;
        Error ->
            Error
    end.

%% The edge receives no user session: replay the signed subject and current ACL.
edge_target(Ticket, Seq) when is_binary(Ticket), is_integer(Seq), Seq >= 0 ->
    case secret() of
        {ok, Key} ->
            case imboy_jwt:verify(Ticket, Key) of
                {ok, #{
                    <<"aud">> := ?AUD,
                    <<"sub">> := ?AUD,
                    <<"uid">> := Uid,
                    <<"rid">> := Rid
                }} ->
                    case metadata(Uid, Rid, Ticket, Seq) of
                        {ok, P} -> edge_part(Uid, Rid, Ticket, Seq, P);
                        Error -> Error
                    end;
                _ ->
                    {error, playback_ticket_invalid}
            end;
        Error ->
            Error
    end;
edge_target(_, _) ->
    {error, playback_ticket_invalid}.

edge_part(Uid, Rid, Ticket, Seq, P) ->
    case part_location(Uid, Rid, Ticket, Seq, P) of
        {ok, Location, Size, Hash} ->
            %% V3 TTL 封顶：parts presign 120s（冻结矩阵上限）。
            case attachment_storage_garage:presign_snapshot(Location, 120) of
                {ok, Url} -> {ok, {verified_part, Url, Size, Hash}};
                Error -> Error
            end;
        Error ->
            Error
    end.

%% V3 下载直连：同一 recheck/winner/legacy 链 → 客户端 endpoint 直签。
%% 返回 {ok, Url, ExpiresAt, Size, Hash}（size/sha256 为既有有界 metadata）。
%% 调用方必须已重验 ACL（票据 verify + recheck_part）。
mint_part(Uid, Rid, Ticket, Seq) when is_binary(Ticket), is_integer(Seq), Seq >= 0 ->
    case metadata(Uid, Rid, Ticket, Seq) of
        {ok, P} ->
            case part_location(Uid, Rid, Ticket, Seq, P) of
                {ok, Location, Size, Hash} ->
                    case attachment_client_presign:presign_frozen(Location, 120) of
                        {ok, Url, ExpiresAt} -> {ok, {Url, ExpiresAt, Size, Hash}};
                        {error, _} -> {error, playback_media_unavailable}
                    end;
                Error ->
                    Error
            end;
        Error ->
            Error
    end;
mint_part(_, _, _, _) ->
    {error, playback_ticket_invalid}.

%% @doc 分片 winner/legacy 位置解析（recheck_part + direct 账本复核；
%% legacy 历史分片必须持可信 SHA-256 proof receipt，否则 fail-closed）。
part_location(Uid, Rid, Ticket, Seq, P) ->
    Aid = maps:get(<<"attachment_id">>, P),
    Size = maps:get(<<"byte_size">>, P),
    Hash = maps:get(<<"sha256">>, P),
    case recheck_part(Uid, Rid, Ticket, Seq, P) of
        ok ->
            case
                elib_pg:with_conn(fun(C) ->
                    case
                        elib_pg:query(
                            C,
                            <<
                                "SELECT * FROM attachment WHERE id=$1 AND size=$2 "
                                "AND lifecycle_state='live'"
                            >>,
                            [Aid, Size]
                        )
                    of
                        {ok, [#{<<"path">> := Path} = Row]} ->
                            case attachment_repo:verify_direct_winner_tx(C, Path) of
                                ok -> {ok, Row};
                                {error, not_confirmed} -> legacy_part_tx(C, Path, Row);
                                _ -> {error, playback_media_unavailable}
                            end;
                        _ ->
                            {error, playback_media_unavailable}
                    end
                end)
            of
                {ok, #{<<"path">> := Path} = Row} ->
                    case attachment_storage:frozen_location(Path, Row) of
                        {ok, #{driver := garage} = Location} ->
                            {ok, Location, Size, Hash};
                        _ ->
                            {error, playback_media_unavailable}
                    end;
                Error ->
                    Error
            end;
        Error ->
            Error
    end.

%% Only an object with no direct ledger can take the legacy hash-verified path.
%% V3（B01 §7 gate 4 / B09）：legacy 历史分片必须持**可信 SHA-256 proof
%% receipt**（独立 worker 对物理对象字节核对后落账
%% attachment_talk_part_proof）——无 proof fail-closed：不晋升、明确错误
%% part_proof_required（Edge 的逐请求字节 hash 比对职责随其退役移交）。
legacy_part_tx(C, Path, Row) ->
    Sql = <<
        "SELECT EXISTS (SELECT 1 FROM attach_pending WHERE object_key=$1 AND direct_state IS NOT NULL) "
        "OR EXISTS (SELECT 1 FROM attach_direct_attempt WHERE object_key=$1) AS direct"
    >>,
    case elib_pg:query(C, Sql, [Path]) of
        {ok, [#{<<"direct">> := false}]} -> require_part_proof_tx(C, Path, Row);
        _ -> {error, playback_media_unavailable}
    end.

require_part_proof_tx(C, Path, Row) ->
    Sql = <<
        "SELECT 1 FROM attachment_talk_part_proof"
        " WHERE object_key=$1 AND sha256=$2 AND size=$3"
    >>,
    case
        elib_pg:query(C, Sql, [Path, maps:get(<<"file_hash256">>, Row), maps:get(<<"size">>, Row)])
    of
        {ok, [_]} -> {ok, Row};
        {ok, []} -> {error, part_proof_required};
        {error, _} -> {error, part_proof_required}
    end.

verified(Uid, Rid, Ticket) when is_binary(Ticket) ->
    case secret() of
        {ok, Key} ->
            case imboy_jwt:verify(Ticket, Key) of
                {ok, #{
                    <<"aud">> := ?AUD,
                    <<"sub">> := ?AUD,
                    <<"uid">> := Uid,
                    <<"rid">> := Rid,
                    <<"acl">> := Acl,
                    <<"manifest">> := Hash
                }} ->
                    case snapshot(Uid, Rid) of
                        {ok, Acl, Hash, Parts} -> {ok, Parts};
                        _ -> {error, playback_ticket_invalid}
                    end;
                _ ->
                    {error, playback_ticket_invalid}
            end;
        Error ->
            Error
    end;
verified(_, _, _) ->
    {error, playback_ticket_invalid}.

%% The initial request checks the full manifest. Each block rechecks only the
%% signed manifest identity and the selected part, keeping work bounded.
recheck_part(Uid, Rid, Ticket, Seq, P) ->
    case secret() of
        {ok, Key} ->
            case imboy_jwt:verify(Ticket, Key) of
                {ok, #{
                    <<"aud">> := ?AUD,
                    <<"sub">> := ?AUD,
                    <<"uid">> := Uid,
                    <<"rid">> := Rid,
                    <<"acl">> := Acl,
                    <<"manifest">> := Hash
                }} ->
                    case talk_record_content_common:visible_or_404(Uid, Rid) of
                        {ok, #{<<"acl_revision">> := Acl, <<"media_status">> := Status}} when
                            Status =:= <<"assembling">>;
                            Status =:= <<"retryable_failed">>;
                            Status =:= <<"available">>
                        ->
                            part_still_bound(Rid, Hash, Seq, P);
                        _ ->
                            {error, playback_ticket_invalid}
                    end;
                _ ->
                    {error, playback_ticket_invalid}
            end;
        Error ->
            Error
    end.

part_still_bound(Rid, Hash, Seq, P) ->
    Sql = <<
        "SELECT p.id FROM talk_record_assembly a "
        "JOIN talk_record_audio_part p ON p.record_id=a.record_id AND p.capture_id=a.capture_id "
        "JOIN attachment x ON x.id=p.attachment_id "
        "WHERE a.record_id=$1 AND a.manifest_hash=$2 AND p.seq=$3 AND p.id=$4 "
        "AND p.attachment_id=$5 AND p.sha256=$6 AND p.byte_size=$7 "
        "AND p.upload_status='confirmed' AND x.lifecycle_state='live' AND x.size=p.byte_size "
        "AND EXISTS (SELECT 1 FROM talk_record_attachment_ref r "
        "WHERE r.record_id=p.record_id AND r.capture_id=p.capture_id "
        "AND r.attachment_id=p.attachment_id AND r.role='audio_part' AND r.state='bound' "
        "AND r.business_key=('audio_part:' || p.id::text)) "
        "AND (a.segments -> $3 ->> 'part_id')=p.id::text "
        "AND (a.segments -> $3 ->> 'attachment_id')=p.attachment_id::text "
        "AND (a.segments -> $3 ->> 'sha256')=p.sha256 "
        "AND (a.segments -> $3 ->> 'byte_size')=p.byte_size::text"
    >>,
    Args = [
        Rid,
        Hash,
        Seq,
        maps:get(<<"part_id">>, P),
        maps:get(<<"attachment_id">>, P),
        maps:get(<<"sha256">>, P),
        maps:get(<<"byte_size">>, P)
    ],
    case elib_pg:query(Sql, Args) of
        {ok, [_]} -> ok;
        _ -> {error, playback_media_unavailable}
    end.

snapshot(Uid, Rid) ->
    case talk_record_content_common:visible_or_404(Uid, Rid) of
        {ok, #{<<"acl_revision">> := Acl, <<"media_status">> := Status}} when
            Status =:= <<"assembling">>;
            Status =:= <<"retryable_failed">>;
            Status =:= <<"available">>
        ->
            case elib_pg:with_conn(fun(C) -> snapshot_tx(C, Rid) end) of
                {ok, Hash, Parts} -> {ok, Acl, Hash, Parts};
                Error -> Error
            end;
        {ok, _} ->
            {error, playback_media_unavailable};
        Error ->
            Error
    end.

snapshot_tx(C, Rid) ->
    case
        {
            talk_record_assembly_logic:find_tx(C, Rid),
            talk_record_assembly_logic:confirmed_parts_tx(C, Rid)
        }
    of
        {
            {ok, #{
                <<"capture_id">> := Capture,
                <<"manifest_hash">> := Hash,
                <<"segments">> := Stored
            }},
            {ok, [_ | _] = Rows}
        } ->
            Manifest = talk_record_assembly_logic:build_manifest(Capture, Rows),
            Parts = maps:get(<<"parts">>, Manifest),
            Seqs = [maps:get(<<"seq">>, P) || P <- Parts],
            MaxBytes = maps:get(<<"max_part_bytes">>, talk_record_ds:capabilities(), 0),
            ValidParts = lists:all(
                fun(P) ->
                    maps:get(<<"duration_ms">>, P) > 0 andalso
                        maps:get(<<"byte_size">>, P) > 0 andalso
                        maps:get(<<"byte_size">>, P) =< MaxBytes andalso
                        maps:get(<<"attachment_id">>, P) > 0
                end,
                Parts
            ),
            case
                maps:get(<<"manifest_hash">>, Manifest) =:= Hash andalso
                    talk_record_client_gate:json(Stored) =:= Parts andalso
                    length(Parts) =< 2000 andalso ValidParts andalso
                    Seqs =:= lists:seq(0, length(Seqs) - 1)
            of
                true -> {ok, Hash, Parts};
                false -> {error, playback_media_unavailable}
            end;
        _ ->
            {error, playback_media_unavailable}
    end.

secret() ->
    case application:get_env(imboy, jwt_key) of
        {ok, Key} when is_binary(Key), byte_size(Key) >= 32 -> {ok, Key};
        _ -> {error, playback_signing_key_unavailable}
    end.
