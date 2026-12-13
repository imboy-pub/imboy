-module(channel_admin_revision).
-moduledoc "Serialize role and channel lifecycle transitions with Journal fences.".
-export([
    prepare_tx/3,
    reconcile/2,
    read/3,
    read_live_role/3,
    posting_precondition/2,
    prepare_posting_baseline_tx/2
]).
-export([prepare_channel_delete_tx/2, channel_live/1]).

-spec prepare_tx(pid(), pos_integer(), pos_integer()) -> pos_integer().
prepare_tx(Conn, ChannelId, Uid) ->
    journal_revision_guard:prepare_tx(Conn, key(ChannelId, Uid), role_snapshot(ChannelId, Uid)).

-spec reconcile(pos_integer(), pos_integer()) -> ok | {error, term()}.
reconcile(ChannelId, Uid) ->
    journal_revision_guard:reconcile(key(ChannelId, Uid), role_snapshot(ChannelId, Uid)).

-spec prepare_channel_delete_tx(pid(), pos_integer()) -> ok.
prepare_channel_delete_tx(Conn, ChannelId) ->
    _ = journal_revision_guard:prepare_tx(
        Conn, channel_key(ChannelId), lifecycle_snapshot(ChannelId)
    ),
    ok.

-spec channel_live(pos_integer()) -> {ok, boolean()} | {error, term()}.
channel_live(ChannelId) ->
    case journal_revision_guard:read(channel_key(ChannelId), lifecycle_snapshot(ChannelId)) of
        missing -> {ok, true};
        {resolved, _, <<1>>} -> {ok, true};
        {resolved, _, <<0>>} -> {ok, false};
        {error, _} = Error -> Error;
        _ -> {error, channel_lifecycle_unavailable}
    end.

-spec read(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, pos_integer(), 0..3} | {error, term()}.
read(ChannelId, Uid, Minimum) when is_integer(Minimum), Minimum > 0 ->
    case journal_revision_guard:read(key(ChannelId, Uid), role_snapshot(ChannelId, Uid)) of
        {resolved, Revision, <<Role>>} when Revision >= Minimum, Role =< 3 -> {ok, Revision, Role};
        {error, _} = Error -> Error;
        _ -> {error, channel_role_snapshot_unavailable}
    end.

%% The caller holds the channel lifecycle lock while collecting the baseline.
-spec prepare_posting_baseline_tx(pid(), pos_integer()) -> ok.
prepare_posting_baseline_tx(Conn, Channel) ->
    case channel_admin_repo:posting_users_tx(Conn, Channel) of
        {ok, Users} ->
            lists:foreach(
                fun(#{<<"user_id">> := User}) -> _ = prepare_tx(Conn, Channel, User) end, Users
            );
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

%% Journal append rechecks this exact role in the same command as the write.
-spec posting_precondition(pos_integer(), pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
posting_precondition(ChannelId, Uid) ->
    Key = key(ChannelId, Uid),
    case journal_revision_guard:read(Key, role_snapshot(ChannelId, Uid)) of
        {resolved, Revision, <<Role>>} when Role >= 1, Role =< 3 -> {ok, {Key, Revision, <<Role>>}};
        {resolved, _, <<0>>} -> {error, channel_publish_forbidden};
        {error, _} = Error -> Error;
        _ -> {error, channel_role_snapshot_unavailable}
    end.

%% Read both fences in one Ra operation before exposing a role notice.
-spec read_live_role(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, pos_integer(), 0..3} | {ok, false} | {error, term()}.
read_live_role(ChannelId, Uid, Minimum) when is_integer(Minimum), Minimum > 0 ->
    RoleKey = key(ChannelId, Uid),
    LifecycleKey = channel_key(ChannelId),
    case
        journal_revision_guard:read_many([
            {RoleKey, role_snapshot(ChannelId, Uid)}, {LifecycleKey, lifecycle_snapshot(ChannelId)}
        ])
    of
        {ok, #{LifecycleKey := {resolved, _, <<0>>}}} ->
            {ok, false};
        {ok, #{RoleKey := {resolved, Revision, <<Role>>}, LifecycleKey := Lifecycle}} when
            Revision >= Minimum, Role =< 3
        ->
            case Lifecycle of
                missing -> {ok, Revision, Role};
                {resolved, _, <<1>>} -> {ok, Revision, Role};
                _ -> {error, channel_lifecycle_unavailable}
            end;
        {ok, _} ->
            {error, channel_role_snapshot_unavailable};
        {error, _} = Error ->
            Error
    end.

role_snapshot(ChannelId, Uid) ->
    fun(Conn) ->
        case channel_admin_repo:role_snapshot_tx(Conn, ChannelId, Uid) of
            {ok, Role} -> {ok, <<Role>>};
            {error, _} = Error -> Error
        end
    end.

lifecycle_snapshot(ChannelId) ->
    fun(Conn) ->
        case channel_repo:exists_for_role_tx(Conn, ChannelId) of
            {ok, true} -> {ok, <<1>>};
            {ok, false} -> {ok, <<0>>};
            {error, _} = Error -> Error
        end
    end.

key(ChannelId, Uid) ->
    <<"channel-admin:", (integer_to_binary(ChannelId))/binary, ":",
        (integer_to_binary(Uid))/binary>>.

channel_key(ChannelId) -> <<"channel-lifecycle:", (integer_to_binary(ChannelId))/binary>>.
