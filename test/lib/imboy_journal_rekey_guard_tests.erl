-module(imboy_journal_rekey_guard_tests).

%% IMBOY-PG30-V5（A4）：imboy_journal_rekey_guard:guard/0 定向单测（启动期由
%% imboy_app:start/2 在数据库迁移之前调用）。
%% 形态：无事务 / complete / started / 损坏清单 / 非 map / 缺 state / verify_failed /
%% 孤儿 backup / 仅 lock / 目录不可读（fail-closed）+ 纯判定器分类。
%% 「未完成事务」的结构性判定须与 scripts/release/journal_node_rekey.escript
%% 及 imboy-journal/tools 副本同义（三处实现一致契约）。
%%
%% 每个用例独立的临时 data_dir（TMPDIR 下唯一路径）并在 after 中恢复应用 env：
%% 不能让上一个用例的 rekey-txn 残留影响下一个用例的精确命中断言。

-include_lib("eunit/include/eunit.hrl").

guard_test_() ->
    [
        {"目录不存在 ⇒ 无事务（含 Journal 未初始化的正常路径）", fun case_no_txn/0},
        {"complete 清单 ⇒ 无未完成事务", fun case_complete/0},
        {"started 清单 ⇒ 拒绝启动", fun case_started/0},
        {"损坏清单（不可解析）⇒ 拒绝启动", fun case_unparseable/0},
        {"非 map 清单（JSON 数组）⇒ 拒绝启动", fun case_not_map/0},
        {"缺 state 键的 map 清单 ⇒ 拒绝启动", fun case_missing_state/0},
        {"verify_failed 状态 ⇒ 拒绝启动", fun case_verify_failed/0},
        {"孤儿 txn-*.backup 条目 ⇒ 拒绝启动", fun case_backup/0},
        {"仅 lock ⇒ 拒绝启动（不论持有者）", fun case_lock/0},
        {"rekey-txn 目录不可读 ⇒ fail-closed 拒绝启动", fun case_notdir/0},
        {"纯判定器：lock + backup + 完整/未完成清单的分类清单（与重签工具同义契约）", fun case_classifier/0}
    ].

%% 每个用例：独立 tmp root + 应用 env data_dir 指向它；always 还原。
with_root(Fun) ->
    {ok, Cwd} = file:get_cwd(),
    Root = mktemp_root(),
    ok = load_journal(),
    Original = application:get_env(imboy_journal, data_dir),
    ok = application:set_env(imboy_journal, data_dir, Root),
    try
        Fun(Root)
    after
        rm_rf(Root),
        file:set_cwd(Cwd),
        restore_data_dir(Original)
    end.

load_journal() ->
    case application:load(imboy_journal) of
        ok -> ok;
        {error, {already_loaded, imboy_journal}} -> ok;
        {error, Reason} -> erlang:error({journal_load_failed, Reason})
    end.

restore_data_dir(undefined) ->
    application:unset_env(imboy_journal, data_dir),
    ok;
restore_data_dir({ok, V}) ->
    application:set_env(imboy_journal, data_dir, V),
    ok.

mktemp_root() ->
    Base =
        case os:getenv("TMPDIR") of
            false -> "/tmp";
            "" -> "/tmp";
            D -> string:trim(D, trailing, "/")
        end,
    Dir = filename:join(
        Base,
        "imboy-rekey-guard-" ++ integer_to_list(erlang:unique_integer([positive]))
    ),
    ok = filelib:ensure_dir(filename:join(Dir, ".keep")),
    Dir.

rm_rf(Path) ->
    case file:list_dir(Path) of
        {ok, Entries} ->
            lists:foreach(fun(E) -> rm_rf(filename:join(Path, E)) end, Entries),
            file:del_dir(Path);
        _ ->
            file:delete(Path)
    end.

txn_dir(Root) -> filename:join(Root, "rekey-txn").
txn_path(Root, Name) -> filename:join(txn_dir(Root), Name).

ensure_txn_dir(Root) ->
    ok = filelib:ensure_dir(txn_path(Root, ".keep")).

make_txn(Root, Map) ->
    ensure_txn_dir(Root),
    Json = json:encode(normalize_keys(Map)),
    file:write_file(
        txn_path(Root, "txn-" ++ integer_to_list(erlang:unique_integer([positive])) ++ ".json"),
        Json
    ).

make_raw_txn(Root, Bin) ->
    ensure_txn_dir(Root),
    file:write_file(
        txn_path(Root, "txn-" ++ integer_to_list(erlang:unique_integer([positive])) ++ ".json"),
        Bin
    ).

normalize_keys(Map) ->
    #{atom_to_binary(K, utf8) => V || K := V <- Map}.

%% --- cases -----------------------------------------------------------------

case_no_txn() ->
    with_root(fun(_Root) ->
        ok = imboy_journal_rekey_guard:guard()
    end).

case_complete() ->
    with_root(fun(Root) ->
        ok = make_txn(Root, #{state => <<"complete">>}),
        ok = imboy_journal_rekey_guard:guard()
    end).

case_started() ->
    with_root(fun(Root) ->
        ok = make_txn(Root, #{state => <<"started">>}),
        ?assertError(
            {journal_rekey_txn_guard, {unfinished_txn, _, _}},
            imboy_journal_rekey_guard:guard()
        )
    end).

case_unparseable() ->
    with_root(fun(Root) ->
        ok = make_raw_txn(Root, <<"{not valid json">>),
        ?assertError(
            {journal_rekey_txn_guard, {unfinished_txn, _, [{txn_unparseable, _}]}},
            imboy_journal_rekey_guard:guard()
        )
    end).

case_not_map() ->
    with_root(fun(Root) ->
        ok = make_raw_txn(Root, <<"[1,2,3]">>),
        ?assertError(
            {journal_rekey_txn_guard, {unfinished_txn, _, _}},
            imboy_journal_rekey_guard:guard()
        )
    end).

case_missing_state() ->
    with_root(fun(Root) ->
        ok = make_txn(Root, #{other => true}),
        ?assertError(
            {journal_rekey_txn_guard, {unfinished_txn, _, [{txn_missing_state, _}]}},
            imboy_journal_rekey_guard:guard()
        )
    end).

case_verify_failed() ->
    with_root(fun(Root) ->
        ok = make_txn(Root, #{state => <<"verify_failed">>}),
        ?assertError(
            {journal_rekey_txn_guard, {unfinished_txn, _, [{txn_state, _, <<"verify_failed">>}]}},
            imboy_journal_rekey_guard:guard()
        )
    end).

case_backup() ->
    with_root(fun(Root) ->
        ensure_txn_dir(Root),
        ok = file:make_dir(txn_path(Root, "txn-abc.backup")),
        ?assertError(
            {journal_rekey_txn_guard, {unfinished_txn, _, [{backup_found, _}]}},
            imboy_journal_rekey_guard:guard()
        )
    end).

case_lock() ->
    with_root(fun(Root) ->
        ensure_txn_dir(Root),
        ok = file:write_file(txn_path(Root, "lock"), <<"a4-holder">>),
        ?assertError(
            {journal_rekey_txn_guard, {unfinished_txn, _, [{lock_found, "lock"}]}},
            imboy_journal_rekey_guard:guard()
        )
    end).

case_notdir() ->
    with_root(fun(Root) ->
        %% data_dir 指向一个普通文件 → list_dir(rekey-txn) 返回 enotdir。
        FilePath = filename:join(Root, "not-a-dir"),
        ok = file:write_file(FilePath, <<"x">>),
        ok = application:set_env(imboy_journal, data_dir, FilePath),
        ?assertError(
            {journal_rekey_txn_guard, {txn_dir_unreadable, _, enotdir}},
            imboy_journal_rekey_guard:guard()
        )
    end).

case_classifier() ->
    with_root(fun(Root) ->
        ok = make_txn(Root, #{state => <<"complete">>}),
        ok = make_raw_txn(Root, <<"{}">>),
        ensure_txn_dir(Root),
        ok = file:write_file(txn_path(Root, "lock"), <<>>),
        ok = file:make_dir(txn_path(Root, "txn-x.backup")),
        {ok, Entries} = file:list_dir(txn_dir(Root)),
        Hits = imboy_journal_rekey_guard:hits(txn_dir(Root), lists:sort(Entries)),
        ?assert(lists:keymember(backup_found, 1, Hits)),
        ?assert(lists:keymember(lock_found, 1, Hits)),
        ?assert(length([H || H <- Hits, element(1, H) =:= txn_missing_state]) >= 1),
        ?assertNot(lists:keymember(none, 1, Hits))
    end).
