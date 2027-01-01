-module(c2c_attachment_ref_repo).
-export([recipient_allowed/3]).

%% Preserve conversation access for unbound legacy uploads. Once bound, an
%% independent surviving message is required after a global deletion.
-spec recipient_allowed(pos_integer(), pos_integer(), epgsql:connection() | undefined) -> boolean().
recipient_allowed(Id, Uid, Conn) ->
    Sql = <<
        "SELECT coalesce(bool_or(t.event_id IS NULL),true) AS allowed "
        "FROM public.c2c_attachment_ref r "
        "LEFT JOIN public.msg_s2c_delete_tombstone t "
        "ON (t.conv_key,t.msg_id,t.conv_seq,t.hidden_for_uid)="
        "(r.conv_key,r.msg_id,r.conv_seq,0) "
        "WHERE r.attachment_id=$1 AND r.recipient_id=$2"
    >>,
    Result =
        case Conn of
            undefined -> elib_pg:query(Sql, [Id, Uid]);
            C when is_pid(C) -> elib_pg:query(C, Sql, [Id, Uid])
        end,
    case Result of
        {ok, [#{<<"allowed">> := true}]} -> true;
        _ -> false
    end.
