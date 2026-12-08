-module(msg_journal_c2g_leave).
-moduledoc "Opt-in native self-leave for fenced ordinary groups.".

-export([route/4]).

-spec route(pos_integer(), pos_integer(), binary() | undefined, map()) ->
    pg_owned | ok | {error, binary()}.
route(Group, Actor, Authorization, State) ->
    case
        application:get_env(imboy, journal_c2g_self_leave_enabled, false) =:= true andalso
            application:get_env(imboy, journal_c2g_enabled, false) =:= true andalso
            msg_journal_writer:enabled()
    of
        false -> pg_owned;
        true -> route_enabled(Group, Actor, Authorization, State)
    end.

route_enabled(Group, Actor, Authorization, #{current_did := Did} = State) ->
    case maps:get(jwt_purpose, State, human) of
        human ->
            Sql =
                <<"SELECT gc.cutover_epoch,g.owner_uid,g.scope,g.workspace_id ",
                    "FROM public.msg_journal_c2g_cutover gc JOIN public.\"group\" g ON g.id=gc.group_id ",
                    "WHERE gc.group_id=$1">>,
            case elib_pg:one(Sql, [Group]) of
                {ok, Row} when map_size(Row) =:= 0 -> pg_owned;
                {ok, #{
                    <<"cutover_epoch">> := Epoch,
                    <<"owner_uid">> := Owner,
                    <<"scope">> := <<"personal">>,
                    <<"workspace_id">> := null
                }} when
                    Owner =/= Actor
                ->
                    leave(Group, Actor, Epoch, Did, Authorization);
                _ ->
                    unavailable()
            end;
        _ ->
            pg_owned
    end;
route_enabled(_, _, _, _) ->
    unavailable().

leave(Group, Actor, Epoch, Did, Authorization) ->
    Timeout = application:get_env(imboy_journal, default_timeout, 5000),
    case signed_proof(Actor, Did, Authorization, Timeout) of
        {ok, Proof} ->
            %% Existing clients cannot submit a version. The initial member
            %% version is the only generation this rollout may revoke.
            case imboy_journal:leave_group(Group, Epoch, 1, Proof, Timeout) of
                {ok, {ok, revoked, 2}, _} -> ok;
                {ok, {ok, already_revoked, 2}, _} -> ok;
                _ -> unavailable()
            end;
        _ ->
            unavailable()
    end.

signed_proof(Actor, Did, Authorization, Timeout) when is_binary(Did), byte_size(Did) > 0 ->
    Token = auth_ds:parse_authorization_header(Authorization),
    Key = config_ds:env(jwt_key, <<>>),
    case verify_access_token(Token, Key) of
        {ok, #{
            <<"sub">> := <<"tk">>,
            <<"uid">> := Actor,
            <<"did">> := Did,
            <<"ep">> := Epoch,
            <<"exp">> := Exp
        }} ->
            State = #{
                current_uid => Actor,
                auth_did => Did,
                token_type => <<"tk">>,
                session_epoch => Epoch,
                token_expire_at => Exp,
                journal_session_id => binary:encode_hex(crypto:hash(sha256, Token))
            },
            Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 1800),
            case msg_journal_auth_lease:issue(State, ordinary_session, Ttl, Timeout) of
                {ok, Lease} -> msg_journal_auth_lease:verify(Lease, State, ordinary_session);
                Error -> Error
            end;
        _ ->
            unavailable()
    end;
signed_proof(_, _, _, _) ->
    unavailable().

verify_access_token(Token, Key) when is_binary(Key), byte_size(Key) >= 32 ->
    imboy_jwt:verify(Token, Key);
verify_access_token(_, _) ->
    unavailable().

unavailable() ->
    {error, <<"service_unavailable">>}.
