-module(organization_direct_conversation_attachment_logic).
-moduledoc """
Admission of an unencrypted attachment on the already resolved organization
direct conversation. It never reuses the personal attachment grant.
""".

-export([admit/5]).

-spec admit(pos_integer(), pos_integer(), pos_integer(), pos_integer(), map()) -> boolean().
admit(
    Org,
    Conv,
    From,
    To,
    #{
        journal_auth_context := #{current_uid := From, auth_did := Did},
        <<"sender_did">> := Did,
        <<"msg_type">> := Type,
        <<"payload">> := #{<<"uri">> := Key, <<"size">> := Size} = Body
    } = Data
) when
    is_integer(Org),
    Org > 0,
    is_integer(Conv),
    Conv > 0,
    is_integer(From),
    From > 0,
    is_integer(To),
    To > 0,
    From =/= To,
    is_binary(Did),
    byte_size(Did) > 0,
    (Type =:= <<"image">> orelse Type =:= <<"file">>)
->
    Ref = <<"org_dm:", (integer_to_binary(Org))/binary, ":", (integer_to_binary(Conv))/binary>>,
    Rec = #{<<"scope_ref">> => Ref, <<"path">> => Key},
    maps:get(<<"action">>, Data, <<>>) =:= <<>> andalso
        maps:get(<<"e2ee">>, Data, null) =:= null andalso
        lists:member(maps:get(<<"expire_secs">>, Data, undefined), [undefined, 0]) andalso
        maps:get(<<"reply_to">>, Data, undefined) =:= undefined andalso
        msg_c2c_image_logic:valid_body(Type, maps:remove(<<"client_send_ts">>, Body), From, To, Did) andalso
        %% Use the exact org scope adapter, not attach_logic:authorize/2:
        %% the latter can fall back to a forwarding grant. Both participants
        %% must be current and the object's creation-time visibility anchor
        %% must be in their current membership tenure.
        attach_logic_scope_adapter:authorize(<<"org_dm">>, From, Rec) andalso
        attach_logic_scope_adapter:authorize(<<"org_dm">>, To, Rec) andalso
        organization_direct_attachment_repo:confirmed(Key, From, Ref, Size, proof(Type, Body));
admit(_, _, _, _, _) ->
    false.

proof(<<"image">>, _) ->
    image;
proof(<<"file">>, Body) ->
    {file, maps:get(<<"file_hash256">>, Body)}.
