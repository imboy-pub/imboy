-module(attachment_download_ticket).
-moduledoc "附件下载票据 —— 下载能力使用 purpose-derived key，绝不复用 Human 访问令牌。".
-export([issue/3, verify/2, issue_web/3, verify_web/2]).

%% Download capabilities use a purpose-derived key, never a Human access token.
%% V3 TTL 封顶：ordinary/web 下载票据 120s（兑换=一次 mint，重验 ACL）。
-define(TTL, 120).

issue(Uid, ObjectKey, Secret) when
    is_integer(Uid),
    Uid > 0,
    is_binary(ObjectKey),
    byte_size(ObjectKey) > 0,
    byte_size(ObjectKey) =< 2048,
    is_binary(Secret),
    byte_size(Secret) > 0
->
    Now = erlang:system_time(second),
    {ok,
        imboy_jwt:sign(
            #{
                <<"sub">> => <<"attachment_download">>,
                <<"uid">> => Uid,
                <<"object_key">> => ObjectKey,
                <<"iat">> => Now,
                <<"exp">> => Now + ?TTL
            },
            key(Secret)
        )};
issue(_, _, _) ->
    {error, invalid}.

verify(Ticket, Secret) when
    is_binary(Ticket),
    byte_size(Ticket) =< 8192,
    is_binary(Secret),
    byte_size(Secret) > 0
->
    case imboy_jwt:verify(Ticket, key(Secret)) of
        {ok, #{
            <<"sub">> := <<"attachment_download">>,
            <<"uid">> := Uid,
            <<"object_key">> := ObjectKey,
            <<"iat">> := Issued,
            <<"exp">> := Expires
        }} when
            is_integer(Uid),
            Uid > 0,
            is_binary(ObjectKey),
            byte_size(ObjectKey) > 0,
            byte_size(ObjectKey) =< 2048,
            is_integer(Issued),
            is_integer(Expires),
            Expires > Issued,
            Expires =< Issued + ?TTL
        ->
            {ok, Uid, ObjectKey};
        _ ->
            {error, invalid}
    end;
verify(_, _) ->
    {error, invalid}.

key(Secret) ->
    crypto:mac(hmac, sha256, Secret, <<"imboy:attachment-download:v1">>).

%% A separate derived key prevents downgrading a Web capability to Native.
issue_web(Uid, ObjectKey, Secret) when is_binary(Secret), byte_size(Secret) > 0 ->
    case issue(Uid, ObjectKey, web_key(Secret)) of
        {ok, Ticket} -> {ok, Ticket};
        Error -> Error
    end;
issue_web(_, _, _) ->
    {error, invalid}.
verify_web(Ticket, Secret) when is_binary(Secret), byte_size(Secret) > 0 ->
    verify(Ticket, web_key(Secret));
verify_web(_, _) ->
    {error, invalid}.
web_key(Secret) -> crypto:mac(hmac, sha256, Secret, <<"imboy:web-attachment-download:v1">>).
