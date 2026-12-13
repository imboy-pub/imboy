-module(feature_gate_middleware).
-moduledoc "Cowboy feature-gate 中间件 —— 按 handler_opts 的 required_feature 经 imboy_feature 门控请求。".
-behaviour(cowboy_middleware).

-export([execute/2]).
-include("error_code.hrl").

-spec execute(cowboy_req:req(), map()) ->
    {ok, cowboy_req:req(), map()} | {stop, cowboy_req:req()}.
%% Admission checks both call-scoped leases and their current Ra bindings.
%% Re-reading the product policy here would make that admission depend on PG.
execute(
    Req,
    #{
        handler := rtc_room_handler,
        handler_opts := #{
            action := join,
            jwt_purpose := rtc_native,
            required_feature := rtc,
            rtc_journal_identity := #{current_uid := _, auth_did := _, journal_session_id := _}
        }
    } = Env
) ->
    {ok, Req, Env};
%% Authentication sets this state only after the existing publication is
%% admitted to the WAL-owned channel route and its device lease is checked.
execute(
    Req,
    #{
        handler := channel_handler,
        handler_opts := #{
            action := publish_message,
            required_feature := channel,
            journal_http_auth := #{current_uid := _, auth_did := _, journal_session_id := _}
        }
    } = Env
) ->
    {ok, Req, Env};
execute(
    Req,
    #{
        handler := channel_handler_message,
        handler_opts := #{
            action := Action,
            required_feature := channel,
            journal_http_auth := #{current_uid := _, auth_did := _, journal_session_id := _}
        }
    } = Env
) when Action =:= edit_message; Action =:= revoke_message; Action =:= delete_message ->
    {ok, Req, Env};
%% The compiled Bot send route handles direct admission with a Ra grant.
%% The handler retains the product check for the separate group reply path.
execute(
    Req,
    #{
        handler := bot_handler,
        handler_opts := #{
            action := send_message, required_feature := bot_webhook
        }
    } = Env
) ->
    {ok, Req, Env};
%% Auth supplied this state only after proving ownership and the device lease.
execute(
    #{method := Method} = Req,
    #{
        handler := eb_tenant_handler,
        handler_opts := #{
            action := conversation_messages,
            auth_context := enterprise_member,
            required_feature := enterprise_business,
            journal_http_auth := #{current_uid := _, auth_did := _, journal_session_id := _}
        } =
            Opts
    } = Env
) when
    Method =:= <<"POST">>, is_map_key(cs_owned_send, Opts);
    Method =:= <<"GET">>, is_map_key(cs_owned_replay, Opts)
->
    case
        imboy_feature:compiled(enterprise_business) andalso imboy_feature:compiled(customer_service)
    of
        true -> owned_cs_features(Req, Env);
        false -> disabled(Req)
    end;
execute(
    #{method := <<"POST">>} = Req,
    #{
        handler := eb_tenant_handler,
        handler_opts := #{
            action := ack_delivery,
            auth_context := enterprise_member,
            required_feature := enterprise_business,
            cs_owned_ack := {_, _},
            journal_http_auth := #{current_uid := _, auth_did := _, journal_session_id := _}
        }
    } = Env
) ->
    case
        imboy_feature:compiled(enterprise_business) andalso imboy_feature:compiled(customer_service)
    of
        true -> owned_cs_features(Req, Env);
        false -> disabled(Req)
    end;
execute(
    #{method := Method} = Req,
    #{
        handler := cs_widget_handler,
        handler_opts := #{action := widget_session_messages, required_feature := customer_service}
    } = Env
) when
    Method =:= <<"POST">>; Method =:= <<"GET">>
->
    case
        imboy_feature:compiled(enterprise_business) andalso imboy_feature:compiled(customer_service)
    of
        true -> owned_cs_features(Req, Env);
        false -> disabled(Req)
    end;
execute(Req, #{handler_opts := #{required_feature := Feature}} = Env) ->
    case imboy_feature:ensure_enabled(Req, Feature) of
        ok -> {ok, Req, Env};
        {error, Req1} -> {stop, Req1}
    end;
execute(Req, Env) ->
    {ok, Req, Env}.

owned_cs_features(Req, Env) ->
    case imboy_policy:cached_effective_features() of
        {ok, #{enterprise_business := true, customer_service := true}} ->
            {ok, Req, Env};
        {ok, _} ->
            disabled(Req);
        {error, _} ->
            {stop, elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503)}
    end.

disabled(Req) ->
    {stop,
        elib_response:error(
            Req, imboy_error:error_msg(?ERR_FEATURE_DISABLED), ?ERR_FEATURE_DISABLED
        )}.
