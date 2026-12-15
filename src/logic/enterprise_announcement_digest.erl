-module(enterprise_announcement_digest).

-moduledoc "企业公告逐目标投递的业务载荷摘要。".

-export([digest/2]).

-type target() :: {group | channel | organization, pos_integer()}.
-type content() :: #{
    title := binary(),
    body := binary(),
    url := binary(),
    important := boolean()
}.

%% Call with the validated content for one target. Request keys, batch order
%% and other destinations are deliberately outside this fingerprint.
-spec digest(target(), content()) -> {ok, binary()} | {error, non_canonical}.
digest(
    {Type, Id}, #{title := Title, body := Body, url := Url, important := Important} = Content
) when
    (Type =:= group orelse Type =:= channel orelse Type =:= organization),
    is_integer(Id),
    Id > 0,
    Id =< 9223372036854775807,
    map_size(Content) =:= 4,
    is_binary(Title),
    is_binary(Body),
    is_binary(Url),
    is_boolean(Important)
->
    Data = #{
        <<"target_type">> => atom_to_binary(Type),
        <<"target_id">> => Id,
        <<"title">> => Title,
        <<"body">> => Body,
        <<"url">> => Url,
        <<"important">> => Important
    },
    case enterprise_cursor_v2:canonical_json(Data) of
        {ok, Canonical} ->
            {ok,
                crypto:hash(sha256, <<"enterprise-announcement-delivery-v1", 0, Canonical/binary>>)};
        {error, non_canonical} = Error ->
            Error
    end;
digest(_, _) ->
    {error, non_canonical}.
