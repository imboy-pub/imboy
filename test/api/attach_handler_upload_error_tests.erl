-module(attach_handler_upload_error_tests).
-moduledoc "V3（B01 §4 / B10 / T51）：multipart BEAM 流式直传入口停签发——负向断言套件。".
%% 旧负向矩阵（409/410/413/400 错误映射 + 私有文件生命周期）随端点退役；
%% 本套件改为负向断言：POST /api/v1/attachment/upload 一律
%% 410 multipart_upload_retired + retry_action=upgrade_direct_v1，不再流式
%% 接收正文（不触 multipart 解析/attachment_upload_logic/DB）。
%% presign &method=multipart 的 upload_url 同步停签发（同 410 信封）。

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").

upload_retired_test_() ->
    [
        {"POST upload returns 410 upgrade error without reading body", fun upload_retired/0},
        {"presign method=multipart stops issuing upload_url", fun presign_multipart_retired/0}
    ].

upload_retired() ->
    Modules = [cowboy_req, auth_ds, attachment_upload_logic],
    meck:new(Modules, [passthrough, no_link]),
    try
        Req = #{},
        meck:expect(auth_ds, current_uid, fun(_) -> 7 end),
        meck:expect(cowboy_req, method, fun(_) -> <<"POST">> end),
        meck:expect(cowboy_req, parse_qs, fun(_) ->
            [
                {<<"object_key">>, <<"u7/file/20260911/file_1/x.jpg">>},
                {<<"mime_type">>, <<"image/jpeg">>}
            ]
        end),
        meck:expect(cowboy_req, header, fun(_, _) -> undefined end),
        meck:expect(cowboy_req, set_resp_header, fun(_K, _V, R) -> R end),
        %% 不再流式接收正文：任何 body 读取/解析都视为失败
        meck:expect(cowboy_req, read_body, fun(_R, _O) ->
            erlang:error(body_must_not_be_read)
        end),
        meck:expect(cowboy_req, reply, fun(HttpStatus, Headers, Body, R) ->
            R#{test_status => HttpStatus, test_headers => Headers, test_body => Body}
        end),
        meck:expect(attachment_upload_logic, upload_multipart, fun(_, _, _, _, _) ->
            erlang:error(upload_logic_must_not_be_reached)
        end),
        {ok, Result, #{}} = attach_handler:init(Req, #{action => upload}),
        ?assertEqual(410, maps:get(test_status, Result)),
        Envelope = jsone:decode(maps:get(test_body, Result)),
        ?assertEqual(410, maps:get(<<"code">>, Envelope)),
        ?assertEqual(<<"multipart_upload_retired">>, maps:get(<<"msg">>, Envelope)),
        Meta = maps:get(<<"payload">>, Envelope),
        ?assertEqual(<<"upgrade_direct_v1">>, maps:get(<<"retry_action">>, Meta)),
        ?assertEqual(
            <<"/api/v1/attachment/direct/register">>, maps:get(<<"upgrade">>, Meta)
        ),
        ?assertEqual(0, meck:num_calls(attachment_upload_logic, upload_multipart, 0)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload(Modules)
    end.

presign_multipart_retired() ->
    Modules = [cowboy_req, auth_ds, attach_logic],
    meck:new(Modules, [passthrough, no_link]),
    try
        meck:expect(auth_ds, current_uid, fun(_) -> 7 end),
        meck:expect(cowboy_req, method, fun(_) -> <<"GET">> end),
        meck:expect(cowboy_req, parse_qs, fun(_) ->
            [
                {<<"filename">>, <<"x.jpg">>},
                {<<"mime_type">>, <<"image/jpeg">>},
                {<<"method">>, <<"multipart">>}
            ]
        end),
        meck:expect(cowboy_req, header, fun(_, _) -> undefined end),
        meck:expect(cowboy_req, set_resp_header, fun(_K, _V, R) -> R end),
        meck:expect(cowboy_req, reply, fun(HttpStatus, Headers, Body, R) ->
            R#{test_status => HttpStatus, test_headers => Headers, test_body => Body}
        end),
        %% multipart 在 presign 投影前即拒：attach_logic:presign 不应被触达
        meck:expect(attach_logic, presign, fun(_U, _F, _M, _S, _R, _C) ->
            erlang:error(presign_must_not_be_reached)
        end),
        {ok, Result, #{}} = attach_handler:init(#{}, #{action => presign}),
        ?assertEqual(410, maps:get(test_status, Result)),
        Envelope = jsone:decode(maps:get(test_body, Result)),
        ?assertEqual(410, maps:get(<<"code">>, Envelope)),
        ?assertEqual(<<"multipart_upload_retired">>, maps:get(<<"msg">>, Envelope)),
        ?assertEqual(0, meck:num_calls(attach_logic, presign, 6)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload(Modules)
    end.
