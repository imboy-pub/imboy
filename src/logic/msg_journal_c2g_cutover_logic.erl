-module(msg_journal_c2g_cutover_logic).
-moduledoc "Group cutover activation orchestration over the committed PostgreSQL fence.".

-export([activate/3, activate_new_personal/3, activate_new_workspace/3]).

%% The independent read intentionally cannot see an uncommitted preparation.
%% This is a control-plane operation; there is no public HTTP activation route.
-spec activate(pos_integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
activate(Gid, Epoch, Timeout) when
    is_integer(Gid),
    Gid > 0,
    is_integer(Epoch),
    Epoch > 0,
    is_integer(Timeout),
    Timeout > 0
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            activate_committed_fence(Gid, Epoch, Tenant, Timeout, compatible);
        _ ->
            {error, journal_group_cutover_unavailable}
    end;
activate(_, _, _) ->
    {error, invalid_group_cutover}.

%% Automatic creation must admit a complete role authority, never rely on
%% the compatibility allowance for old Journal versions or parent scopes.
-spec activate_new_personal(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
activate_new_personal(Gid, Epoch, Timeout) when
    is_integer(Gid), Gid > 0, is_integer(Epoch), Epoch > 0, is_integer(Timeout), Timeout > 0
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            activate_committed_fence(Gid, Epoch, Tenant, Timeout, strict);
        _ ->
            {error, journal_group_cutover_unavailable}
    end;
activate_new_personal(_, _, _) ->
    {error, invalid_group_cutover}.

-spec activate_new_workspace(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
activate_new_workspace(Gid, Epoch, Timeout) when
    is_integer(Gid), Gid > 0, is_integer(Epoch), Epoch > 0, is_integer(Timeout), Timeout > 0
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            activate_committed_fence(Gid, Epoch, Tenant, Timeout, strict_workspace);
        _ ->
            {error, journal_group_cutover_unavailable}
    end;
activate_new_workspace(_, _, _) ->
    {error, invalid_group_cutover}.

activate_committed_fence(Gid, Epoch, Tenant, Timeout, Mode) ->
    case msg_journal_c2g_cutover_repo:committed_fence(Gid) of
        {ok, #{
            <<"cutover_epoch">> := Epoch,
            <<"pg_high_water_seq">> := HighWater,
            <<"member_baseline">> := Encoded,
            <<"workspace_scope">> := true,
            <<"discussion_group">> := false
        }} when Mode =:= compatible; Mode =:= strict_workspace ->
            case
                group_parent_authority_logic:initialize_workspace(
                    Gid,
                    Epoch,
                    Tenant,
                    HighWater,
                    msg_journal_c2g_cutover_repo:decode_baseline(Encoded),
                    Timeout
                )
            of
                {ok, Mapping} ->
                    case
                        workspace_roles(Tenant, Gid, Epoch, Timeout, Mode)
                    of
                        ok -> {ok, Mapping};
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {ok, #{
            <<"cutover_epoch">> := Epoch,
            <<"pg_high_water_seq">> := HighWater,
            <<"member_baseline">> := Encoded,
            <<"personal_scope">> := true,
            <<"discussion_group">> := true
        }} when Mode =:= compatible ->
            case
                group_parent_authority_logic:initialize_channel(
                    Gid,
                    Epoch,
                    Tenant,
                    HighWater,
                    msg_journal_c2g_cutover_repo:decode_baseline(Encoded),
                    Timeout
                )
            of
                {ok, Mapping} ->
                    case
                        msg_journal_c2g_cutover_repo:ensure_parent_moderation_roles(
                            Tenant, Gid, Epoch, Timeout, channel
                        )
                    of
                        ok -> {ok, Mapping};
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {ok, #{<<"cutover_epoch">> := Epoch, <<"discussion_group">> := true}} ->
            {error, group_channel_parent_authority_unavailable};
        {ok, #{
            <<"cutover_epoch">> := Epoch,
            <<"pg_high_water_seq">> := HighWater,
            <<"member_baseline">> := Encoded,
            <<"personal_scope">> := PersonalScope,
            <<"discussion_group">> := false
        }} when Mode =:= compatible; Mode =:= strict, PersonalScope =:= true ->
            Members = msg_journal_c2g_cutover_repo:decode_baseline(Encoded),
            case
                msg_journal_route_group_write:activate_group_baseline(
                    Gid, Tenant, Epoch, HighWater, Members, Timeout
                )
            of
                {ok, {ok, Mapping}, _} ->
                    bind_personal_scope(PersonalScope, Tenant, Gid, Epoch, Mapping, Timeout, Mode);
                {ok, {error, Reason}, _} ->
                    {error, Reason};
                {timeout, _} ->
                    {error, outcome_unknown};
                {error, _} = Error ->
                    Error
            end;
        {ok, Empty} when map_size(Empty) =:= 0 ->
            {error, group_cutover_not_prepared};
        {ok, _} ->
            {error, cutover_epoch_conflict};
        {error, _} = Error ->
            Error
    end.

workspace_roles(Tenant, Gid, Epoch, Timeout, compatible) ->
    msg_journal_c2g_cutover_repo:ensure_parent_moderation_roles(
        Tenant, Gid, Epoch, Timeout, workspace
    );
workspace_roles(Tenant, Gid, Epoch, Timeout, strict_workspace) ->
    msg_journal_c2g_cutover_repo:ensure_parent_moderation_roles(
        Tenant, Gid, Epoch, Timeout, workspace, strict
    ).

bind_personal_scope(false, _Tenant, _Gid, _Epoch, Mapping, _Timeout, compatible) ->
    {ok, Mapping};
bind_personal_scope(true, Tenant, Gid, Epoch, Mapping, Timeout, Mode) ->
    case msg_journal_route_group_read:record_personal_group_scope(Tenant, Gid, Epoch, Timeout) of
        {ok, ok, _} ->
            case bind_personal_roles(Tenant, Gid, Epoch, Timeout, Mode) of
                ok -> {ok, Mapping};
                {error, _} = Error -> Error
            end;
        {ok, {error, unsupported_command}, _} when Mode =:= compatible ->
            {ok, Mapping};
        {ok, {error, Reason}, _} ->
            {error, Reason};
        {timeout, _} ->
            {error, outcome_unknown};
        {error, _} = Error ->
            Error
    end.

%% Keep the existing exported /5 seam for operator compatibility tests.
bind_personal_roles(Tenant, Gid, Epoch, Timeout, compatible) ->
    msg_journal_c2g_cutover_repo:bind_moderation_roles(Tenant, Gid, Epoch, Timeout, personal);
bind_personal_roles(Tenant, Gid, Epoch, Timeout, strict) ->
    msg_journal_c2g_cutover_repo:bind_moderation_roles(
        Tenant, Gid, Epoch, Timeout, personal, strict
    ).
