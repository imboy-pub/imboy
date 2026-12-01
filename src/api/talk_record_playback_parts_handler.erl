-module(talk_record_playback_parts_handler).
-moduledoc "Short-lived, authenticated source-part playback.".
-export([init/2]).

init(Req, State) ->
    Result = handle(Req, State),
    {ok, Result, State}.

handle(Req, #{action := list} = State) ->
    case {cowboy_req:method(Req), maps:get(current_uid, State, 0), talk_record_http:path_id(Req)} of
        {<<"POST">>, Uid, {ok, Rid}} when is_integer(Uid), Uid > 0 ->
            talk_record_http:respond_ok(Req, talk_record_playback_parts:open(Uid, Rid));
        _ ->
            talk_record_http:method_not_allowed(Req)
    end;
handle(Req, State) ->
    Method = cowboy_req:method(Req),
    Uid = maps:get(current_uid, State, 0),
    case {Method, Uid, talk_record_http:path_id(Req), seq(Req), ticket(Req)} of
        {M, U, {ok, Rid}, {ok, Seq}, Ticket} when
            (M =:= <<"GET">> orelse M =:= <<"HEAD">>),
            is_integer(U),
            U > 0,
            is_binary(Ticket),
            byte_size(Ticket) > 0
        ->
            stream(Req, U, Rid, Ticket, Seq);
        _ ->
            deny(Req, playback_ticket_invalid)
    end.

seq(Req) ->
    S = cowboy_req:binding(seq, Req, <<>>),
    case
        byte_size(S) > 0 andalso byte_size(S) =< 6 andalso
            lists:all(fun(C) -> C >= $0 andalso C =< $9 end, binary_to_list(S))
    of
        true -> {ok, binary_to_integer(S)};
        false -> error
    end.

ticket(Req) ->
    case [V || {<<"ticket">>, V} <- cowboy_req:parse_qs(Req)] of
        [T] when is_binary(T), byte_size(T) =< 8192 -> T;
        _ -> undefined
    end.

stream(Req, Uid, Rid, Ticket, Seq) ->
    case talk_record_playback_parts:metadata(Uid, Rid, Ticket, Seq) of
        {ok, P} -> respond(Req, Uid, Rid, Ticket, Seq, P);
        {error, Reason} -> deny(Req, Reason)
    end.

respond(Req, Uid, Rid, Ticket, Seq, P) ->
    Size = maps:get(<<"byte_size">>, P),
    case cowboy_req:method(Req) of
        <<"HEAD">> ->
            %% HEAD 语义不变：有界元数据 + 逐请求 recheck（Range 探测保留）。
            case
                talk_record_playback_handler:byte_range(cowboy_req:header(<<"range">>, Req), Size)
            of
                {ok, Status, Start, Length} ->
                    H = headers(Status, Start, Length, Size),
                    case talk_record_playback_parts:recheck_part(Uid, Rid, Ticket, Seq, P) of
                        ok -> cowboy_req:stream_reply(Status, H, Req);
                        {error, Reason} -> deny(Req, Reason)
                    end;
                _ ->
                    cowboy_req:reply(
                        416,
                        #{
                            <<"cache-control">> => <<"no-store">>,
                            <<"content-range">> =>
                                <<"bytes */", (integer_to_binary(Size))/binary>>
                        },
                        <<>>,
                        Req
                    )
            end;
        _ ->
            %% V3 下载直连：GET 不再 302 边缘——直签 presigned GET，回
            %% JSON 信封 {url, expires_at(unix 秒), method} + 既有有界
            %% metadata（size/sha256）；播放器直连 S3（Range resume）。
            mint_envelope(Req, Uid, Rid, Ticket, Seq)
    end.

mint_envelope(Req, Uid, Rid, Ticket, Seq) ->
    case talk_record_playback_parts:mint_part(Uid, Rid, Ticket, Seq) of
        {ok, {Url, ExpiresAt, Size, Hash}} ->
            Req1 = cowboy_req:set_resp_header(
                <<"cache-control">>, <<"private, no-store">>, Req
            ),
            elib_response:success(
                Req1,
                #{
                    <<"url">> => Url,
                    <<"expires_at">> => ExpiresAt,
                    <<"method">> => <<"GET">>,
                    <<"size">> => Size,
                    <<"sha256">> => Hash
                },
                "success."
            );
        {error, Reason} ->
            deny(Req, Reason)
    end.

headers(Status, Start, Length, Size) ->
    H = #{
        <<"content-type">> => <<"audio/aac">>,
        <<"content-length">> => integer_to_binary(Length),
        <<"accept-ranges">> => <<"bytes">>,
        <<"cache-control">> => <<"private, no-store">>,
        <<"x-content-type-options">> => <<"nosniff">>
    },
    case Status of
        206 ->
            H#{
                <<"content-range">> =>
                    <<"bytes ", (integer_to_binary(Start))/binary, "-",
                        (integer_to_binary(Start + Length - 1))/binary, "/",
                        (integer_to_binary(Size))/binary>>
            };
        _ ->
            H
    end.

deny(Req, Reason) ->
    Status =
        case Reason of
            not_found -> 404;
            %% legacy 分片无 SHA-256 proof receipt → fail-closed（B09）：
            %% 与媒体不可用同档 409，不晋升不隐藏为 403 授权噪声。
            R when R =:= playback_media_unavailable; R =:= part_proof_required -> 409;
            playback_busy -> 429;
            _ -> 403
        end,
    Headers =
        case Status of
            429 -> #{<<"cache-control">> => <<"no-store">>, <<"retry-after">> => <<"1">>};
            _ -> #{<<"cache-control">> => <<"no-store">>}
        end,
    cowboy_req:reply(Status, Headers, <<>>, Req).
