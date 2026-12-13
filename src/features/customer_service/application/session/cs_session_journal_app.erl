%%% @doc 会话应用面向 Journal 权威的受信事务委派：坐席授权预检与保留策略下的写入，
%%% 由 Enterprise Business 的 canonical 事务在同一连接上调用（铁律 5：跨 Feature
%%% 只经 facade）。本模块不做裁决，只把调用归位到 application 层的 store 端口。
-module(cs_session_journal_app).
-moduledoc "Journal-authority transaction delegations of the customer service session application.".

-export([prepare_journal_seat_authority_tx/3, with_journal_policy_insert/6]).

prepare_journal_seat_authority_tx(Conn, Org, Identity) ->
    cs_app_support:with_store(#{}, fun(Store) ->
        Store:prepare_journal_seat_authority_tx(Conn, Org, Identity)
    end).

with_journal_policy_insert(Org, Workspace, Id, Version, Days, Insert) ->
    cs_app_support:with_store(#{}, fun(Store) ->
        Store:with_journal_policy_insert(Org, Workspace, Id, Version, Days, Insert)
    end).
