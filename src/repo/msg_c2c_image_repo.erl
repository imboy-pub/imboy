-module(msg_c2c_image_repo).
-export([confirmed/5]).

%% A client URI alone is never proof of ownership or successful Direct V1 finalization.
-spec confirmed(binary(), pos_integer(), binary(), pos_integer(), image | {file, binary()}) ->
    boolean().
confirmed(Key, Owner, Conversation, Size, Proof) ->
    {Filter, Extra} =
        case Proof of
            image ->
                {
                    <<
                        "AND a.mime_type IN ('image/png','image/jpeg','image/webp','image/gif') "
                        "AND p.upload_registration->'declaration'->>'purpose'='message' "
                    >>,
                    []
                };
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
        "AND a.scope='c2c' AND a.scope_ref=$3 AND a.size=$4 "
        "AND a.cipher IS NULL AND a.status=1 AND a.lifecycle_state='live' ",
        Filter/binary,
        "FOR SHARE OF a,p"
    >>,
    Result =
        elib_pg:with_tx(fun(Conn) ->
            case elib_pg:query(Conn, Sql, [Key, Owner, Conversation, Size | Extra]) of
                {ok, [_]} -> attachment_repo:verify_direct_winner_tx(Conn, Key) =:= ok;
                _ -> false
            end
        end),
    case Result of
        true -> true;
        _ -> false
    end.
