-module(organization_direct_attachment_repo).
-moduledoc """
Read the confirmed Direct V1 winner for an exact organization DM scope.
This deliberately does not use the personal C2C attachment grant.
""".

-export([confirmed/5]).

-spec confirmed(
    binary(), pos_integer(), binary(), pos_integer(), image | {image, binary()} | {file, binary()}
) ->
    boolean().
confirmed(Key, Owner, ScopeRef, Size, Proof) ->
    {Filter, Extra} =
        case Proof of
            image ->
                {image_filter(), []};
            {image, Sha} ->
                {<<(image_filter())/binary, "AND a.file_hash256=$5 ">>, [Sha]};
            {file, Sha} ->
                {
                    <<
                        "AND a.mime_type='application/octet-stream' AND a.file_hash256=$5 "
                        "AND p.upload_registration->'declaration'->>'purpose'='attachment' "
                    >>,
                    [Sha]
                }
        end,
    Sql = <<
        "SELECT a.id FROM public.attachment a JOIN public.attach_pending p "
        "ON p.object_key=a.path AND p.confirmed_attachment_id=a.id "
        "WHERE a.path=$1 AND a.creator_user_id=$2 AND p.creator_user_id=$2 "
        "AND a.scope='org_dm' AND p.scope='org_dm' AND a.scope_ref=$3 "
        "AND p.upload_registration->'declaration'->>'scope_ref'=$3 "
        "AND (p.scope_ref IS NULL OR p.scope_ref=$3) "
        "AND a.size=$4 AND a.cipher IS NULL AND a.status=1 AND a.lifecycle_state='live' ",
        Filter/binary,
        "FOR SHARE OF a,p"
    >>,
    Result =
        elib_pg:with_tx(fun(Conn) ->
            case elib_pg:query(Conn, Sql, [Key, Owner, ScopeRef, Size | Extra]) of
                {ok, [_]} -> attachment_repo:verify_direct_winner_tx(Conn, Key) =:= ok;
                _ -> false
            end
        end),
    Result =:= true.

%% Existing App org_dm uploads use attachment purpose, even for images.
%% Both allowed purposes must be unanchored, confirmed Direct V1 winners.
%% File and personal/group policies remain independent.
image_filter() ->
    <<
        "AND a.mime_type IN ('image/png','image/jpeg','image/webp','image/gif') "
        "AND p.upload_registration->'declaration'->>'purpose' IN ('message','attachment') "
        "AND p.upload_registration->'declaration'->>'anchor_msg_id' IS NULL "
    >>.
