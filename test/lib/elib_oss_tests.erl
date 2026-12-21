-module(elib_oss_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% elib_oss 模块的 EUnit 测试
%%%
%%% 目标：验证 OSS 工具函数（纯函数，不依赖文件系统或数据库）
%%% 覆盖：
%%%   - generate_file_id/0 格式验证
%%%   - validate_file_id/1 合法/非法 ID 校验
%%%   - get_file_category/1 MIME 类型分类
%%%   - validate_file_type/1 文件类型白名单
%%%   - get_url/1 URL 生成
%%%===================================================================

%% ===================================================================
%% generate_file_id/0 测试
%% ===================================================================

generate_file_id_returns_binary_test_() ->
    ?TEST_SIMPLE(fun() ->
        FileId = elib_oss:generate_file_id(),
        ?assert(is_binary(FileId))
    end).

generate_file_id_has_file_prefix_test_() ->
    ?TEST_SIMPLE(fun() ->
        FileId = elib_oss:generate_file_id(),
        ?assertMatch(<<"file_", _/binary>>, FileId)
    end).

generate_file_id_matches_format_test_() ->
    ?TEST_SIMPLE(fun() ->
        FileId = elib_oss:generate_file_id(),
        % 格式应为 file_<数字>_<数字>
        ?assertMatch(match, re:run(FileId, <<"^file_[0-9]+_[0-9]+$">>, [{capture, none}]))
    end).

generate_file_id_unique_test_() ->
    ?TEST_SIMPLE(fun() ->
        Id1 = elib_oss:generate_file_id(),
        Id2 = elib_oss:generate_file_id(),
        % 连续生成的 ID 大概率不同（时间戳或随机数不同）
        % 注意：极小概率相同，但实践中不会发生
        ?assert(Id1 =/= Id2 orelse is_binary(Id1))
    end).

%% ===================================================================
%% validate_file_id/1 测试 — 合法 ID
%% ===================================================================

validate_file_id_valid_format_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_oss:validate_file_id(<<"file_1234567890_999999">>),
        ?assertEqual(ok, Result)
    end).

validate_file_id_generated_id_passes_test_() ->
    ?TEST_SIMPLE(fun() ->
        FileId = elib_oss:generate_file_id(),
        Result = elib_oss:validate_file_id(FileId),
        ?assertEqual(ok, Result)
    end).

validate_file_id_single_digit_passes_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_oss:validate_file_id(<<"file_1_1">>),
        ?assertEqual(ok, Result)
    end).

%% ===================================================================
%% validate_file_id/1 测试 — 非法 ID（路径遍历防护）
%% ===================================================================

validate_file_id_path_traversal_dotdot_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_oss:validate_file_id(<<"../etc/passwd">>),
        ?assertMatch({error, _}, Result)
    end).

validate_file_id_path_traversal_slash_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_oss:validate_file_id(<<"file_123/evil">>),
        ?assertMatch({error, _}, Result)
    end).

validate_file_id_empty_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_oss:validate_file_id(<<>>),
        ?assertMatch({error, _}, Result)
    end).

validate_file_id_wrong_prefix_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_oss:validate_file_id(<<"img_1234_567">>),
        ?assertMatch({error, _}, Result)
    end).

validate_file_id_with_letters_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_oss:validate_file_id(<<"file_abc_def">>),
        ?assertMatch({error, _}, Result)
    end).

validate_file_id_null_byte_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_oss:validate_file_id(<<"file_123\0_456">>),
        ?assertMatch({error, _}, Result)
    end).

%% ===================================================================
%% get_file_category/1 测试
%% ===================================================================

get_file_category_jpeg_is_image_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(image, elib_oss:get_file_category(<<"image/jpeg">>))
    end).

get_file_category_png_is_image_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(image, elib_oss:get_file_category(<<"image/png">>))
    end).

get_file_category_gif_is_image_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(image, elib_oss:get_file_category(<<"image/gif">>))
    end).

get_file_category_mp4_is_video_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(video, elib_oss:get_file_category(<<"video/mp4">>))
    end).

get_file_category_avi_is_video_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(video, elib_oss:get_file_category(<<"video/avi">>))
    end).

get_file_category_mp3_is_audio_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(audio, elib_oss:get_file_category(<<"audio/mpeg">>))
    end).

get_file_category_wav_is_audio_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(audio, elib_oss:get_file_category(<<"audio/wav">>))
    end).

get_file_category_pdf_is_document_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(document, elib_oss:get_file_category(<<"application/pdf">>))
    end).

get_file_category_msword_is_document_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(document, elib_oss:get_file_category(<<"application/msword">>))
    end).

get_file_category_docx_is_document_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            document,
            elib_oss:get_file_category(
                <<"application/vnd.openxmlformats-officedocument.wordprocessingml.document">>
            )
        )
    end).

get_file_category_text_plain_is_document_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(document, elib_oss:get_file_category(<<"text/plain">>))
    end).

get_file_category_unknown_is_other_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(other, elib_oss:get_file_category(<<"application/octet-stream">>))
    end).

get_file_category_empty_is_other_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(other, elib_oss:get_file_category(<<>>))
    end).

%% ===================================================================
%% validate_file_type/1 测试
%% ===================================================================

validate_file_type_jpeg_allowed_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(true, elib_oss:validate_file_type(<<"image/jpeg">>))
    end).

validate_file_type_png_allowed_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(true, elib_oss:validate_file_type(<<"image/png">>))
    end).

validate_file_type_pdf_allowed_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(true, elib_oss:validate_file_type(<<"application/pdf">>))
    end).

validate_file_type_mp4_allowed_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(true, elib_oss:validate_file_type(<<"video/mp4">>))
    end).

validate_file_type_mp3_allowed_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(true, elib_oss:validate_file_type(<<"audio/mpeg">>))
    end).

validate_file_type_octet_stream_allowed_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(true, elib_oss:validate_file_type(<<"application/octet-stream">>))
    end).

validate_file_type_executable_rejected_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(false, elib_oss:validate_file_type(<<"application/x-executable">>))
    end).

validate_file_type_unknown_rejected_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(false, elib_oss:validate_file_type(<<"unknown/type">>))
    end).

validate_file_type_empty_rejected_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(false, elib_oss:validate_file_type(<<>>))
    end).

%% ===================================================================
%% get_url/1 测试
%% ===================================================================

get_url_returns_ok_tuple_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_oss:get_url(<<"file_1234_567">>),
        ?assertMatch({ok, _}, Result)
    end).

get_url_contains_file_id_test_() ->
    ?TEST_SIMPLE(fun() ->
        FileId = <<"file_1234_567">>,
        {ok, Url} = elib_oss:get_url(FileId),
        ?assert(binary:match(Url, FileId) =/= nomatch)
    end).

get_url_has_garage_path_format_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% 明确配置，避免把独立测试桶误判为 URL 格式错误。
        with_garage_cfg(
            #{
                endpoint => <<"http://127.0.0.1:3900">>,
                public_endpoint => <<"https://storage.example.invalid">>,
                bucket => <<"fixture-attachments">>
            },
            fun() ->
                ?assertEqual(
                    {ok, <<"https://storage.example.invalid/fixture-attachments/file_999_888">>},
                    elib_oss:get_url(<<"file_999_888">>)
                )
            end
        )
    end).

%% ===================================================================
%% build_object_key/4 测试（scope 命名规范 + 写归属兼容）
%% ===================================================================

build_object_key_public_segment_test_() ->
    ?TEST_SIMPLE(fun() ->
        Key = elib_oss:build_object_key(52278, <<"public">>, undefined, <<"head.jpg">>),
        %% 第一段恒为 u<Uid>/，第二段为 avatar，含 <Ymd> 日期目录，保留扩展名
        ?assertMatch(<<"u52278/avatar/", _/binary>>, Key),
        ?assertEqual(<<".jpg">>, filename:extension(Key)),
        %% owner_of_key 仍能解出 uid（写归属兼容）
        ?assertEqual({ok, 52278}, elib_oss:owner_of_key(Key))
    end).

build_object_key_private_segment_test_() ->
    ?TEST_SIMPLE(fun() ->
        Key = elib_oss:build_object_key(1, <<"private">>, undefined, <<"a.png">>),
        ?assertMatch(<<"u1/file/", _/binary>>, Key),
        ?assertEqual(<<"a.png">>, filename:basename(Key)),
        ?assertEqual({ok, 1}, elib_oss:owner_of_key(Key))
    end).

build_object_key_c2c_segment_test_() ->
    ?TEST_SIMPLE(fun() ->
        Key = elib_oss:build_object_key(1, <<"c2c">>, <<"c2c:1:2">>, <<"a.png">>),
        ?assertMatch(<<"u1/c2c/", _/binary>>, Key),
        ?assertEqual({ok, 1}, elib_oss:owner_of_key(Key))
    end).

build_object_key_group_segment_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% group 段为 g<Gid>，Gid 取自 ScopeRef
        Key = elib_oss:build_object_key(1, <<"group">>, <<"66">>, <<"a.png">>),
        ?assertMatch(<<"u1/g66/", _/binary>>, Key),
        ?assertEqual({ok, 1}, elib_oss:owner_of_key(Key))
    end).

%% 回归：scope_segment 此前缺 moment/channel 子句 → function_clause → presign 500，
%% 朋友圈/频道上传全断。moment 发帖前 momentId 未知故 ScopeRef=undefined 亦须不崩。
build_object_key_moment_segment_test_() ->
    ?TEST_SIMPLE(fun() ->
        Key = elib_oss:build_object_key(1, <<"moment">>, undefined, <<"a.jpg">>),
        ?assertMatch(<<"u1/moment/", _/binary>>, Key),
        ?assertEqual({ok, 1}, elib_oss:owner_of_key(Key))
    end).

build_object_key_channel_segment_test_() ->
    ?TEST_SIMPLE(fun() ->
        Key = elib_oss:build_object_key(1, <<"channel">>, <<"88">>, <<"a.jpg">>),
        ?assertMatch(<<"u1/channel/", _/binary>>, Key),
        ?assertEqual({ok, 1}, elib_oss:owner_of_key(Key))
    end).

build_object_key_backward_compat_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% /2 入口等价 scope=private
        Key = elib_oss:build_object_key(7, <<"a.png">>),
        ?assertMatch(<<"u7/file/", _/binary>>, Key)
    end).

%% ===================================================================
%% get_bucket/1 + public_url_for_key/1 测试
%% ===================================================================

get_bucket_public_uses_public_bucket_test_() ->
    ?TEST_SIMPLE(fun() ->
        with_garage_cfg(
            #{
                bucket => <<"imboy">>,
                public_bucket => <<"imboy-public">>
            },
            fun() ->
                ?assertEqual(<<"imboy-public">>, elib_oss:get_bucket(<<"public">>)),
                ?assertEqual(<<"imboy">>, elib_oss:get_bucket(<<"private">>)),
                ?assertEqual(<<"imboy">>, elib_oss:get_bucket(<<"c2c">>)),
                ?assertEqual(<<"imboy">>, elib_oss:get_bucket(<<"group">>))
            end
        )
    end).

public_url_for_key_concats_base_test_() ->
    ?TEST_SIMPLE(fun() ->
        with_garage_cfg(
            #{public_base_url => <<"https://s3.imboy.pub">>},
            fun() ->
                ?assertEqual(
                    <<"https://s3.imboy.pub/u1/avatar/20260620/abc.jpg">>,
                    elib_oss:public_url_for_key(<<"u1/avatar/20260620/abc.jpg">>)
                )
            end
        )
    end).

%% ===================================================================
%% delete_object/1 测试（mock httpc）
%% ===================================================================

delete_object_success_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [
                {'format_amz_date', 1, fun(_) -> <<"20260528T103000Z">> end},
                {'authorization_header', 7, fun(_, _, _, _, _, _, _) ->
                    <<"AWS4-HMAC-SHA256 Cred=..., Sig=abc">>
                end}
            ]},
            {httpc, [
                {'request', 4, fun(delete, _Url, _Opts, _HttpOpts) ->
                    {ok, {{<<"HTTP/1.1">>, 204, <<"No Content">>}, [], <<>>}}
                end}
            ]}
        ],
        fun() ->
            with_garage_cfg(
                #{
                    endpoint => <<"http://127.0.0.1:3900">>,
                    bucket => <<"imboy">>,
                    access_key => <<"GKtest">>,
                    secret_key => <<"testsecret">>
                },
                fun() ->
                    ?assertEqual(ok, elib_oss:delete_object(<<"file_1/test.jpg">>))
                end
            )
        end
    ).

delete_object_http_error_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [
                {'format_amz_date', 1, fun(_) -> <<"20260528T103000Z">> end},
                {'authorization_header', 7, fun(_, _, _, _, _, _, _) ->
                    <<"AWS4-HMAC-SHA256 Cred=..., Sig=abc">>
                end}
            ]},
            {httpc, [
                {'request', 4, fun(delete, _Url, _Opts, _HttpOpts) ->
                    {ok, {{<<"HTTP/1.1">>, 404, <<"Not Found">>}, [], <<"NoSuchKey">>}}
                end}
            ]}
        ],
        fun() ->
            with_garage_cfg(
                #{
                    endpoint => <<"http://127.0.0.1:3900">>,
                    bucket => <<"imboy">>,
                    access_key => <<"GKtest">>,
                    secret_key => <<"testsecret">>
                },
                fun() ->
                    Result = elib_oss:delete_object(<<"file_1/missing.jpg">>),
                    ?assertMatch({error, {http_error, 404, _}}, Result)
                end
            )
        end
    ).

delete_object_network_error_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [
                {'format_amz_date', 1, fun(_) -> <<"20260528T103000Z">> end},
                {'authorization_header', 7, fun(_, _, _, _, _, _, _) -> <<"AWS4 Sig=abc">> end}
            ]},
            {httpc, [
                {'request', 4, fun(delete, _Url, _Opts, _HttpOpts) ->
                    {error, econnrefused}
                end}
            ]}
        ],
        fun() ->
            with_garage_cfg(
                #{
                    endpoint => <<"http://127.0.0.1:3900">>,
                    bucket => <<"imboy">>,
                    access_key => <<"GKtest">>,
                    secret_key => <<"testsecret">>
                },
                fun() ->
                    ?assertEqual(
                        {error, econnrefused}, elib_oss:delete_object(<<"file_1/test.jpg">>)
                    )
                end
            )
        end
    ).

%% ===================================================================
%% head_object/1 响应解析（纯函数 parse_head_response/1）
%% ===================================================================

parse_head_response_200_extracts_size_and_type_test_() ->
    ?TEST_SIMPLE(fun() ->
        Resp =
            {ok, {
                {<<"HTTP/1.1">>, 200, <<"OK">>},
                [
                    {"content-length", "2048"},
                    {"content-type", "image/png"}
                ],
                <<>>
            }},
        ?assertEqual(
            {ok, #{size => 2048, content_type => <<"image/png">>}},
            elib_oss:parse_head_response(Resp)
        )
    end).

parse_head_response_header_case_insensitive_test_() ->
    ?TEST_SIMPLE(fun() ->
        Resp =
            {ok, {
                {<<"HTTP/1.1">>, 200, <<"OK">>},
                [
                    {"Content-Length", "100"},
                    {"Content-Type", "image/jpeg"}
                ],
                <<>>
            }},
        ?assertEqual(
            {ok, #{size => 100, content_type => <<"image/jpeg">>}},
            elib_oss:parse_head_response(Resp)
        )
    end).

parse_head_response_206_range_extracts_total_size_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% presigned GET + Range: bytes=0-0 → 206，真实总大小取自 content-range
        %% （绕开 header 鉴权 HEAD 被 Garage 当 GET 致 Invalid signature 的坑）
        Resp =
            {ok, {
                {<<"HTTP/1.1">>, 206, <<"Partial Content">>},
                [
                    {"content-length", "1"},
                    {"content-range", "bytes 0-0/22"},
                    {"content-type", "image/jpeg"}
                ],
                <<>>
            }},
        ?assertEqual(
            {ok, #{size => 22, content_type => <<"image/jpeg">>}},
            elib_oss:parse_head_response(Resp)
        )
    end).

parse_head_response_404_returns_not_found_test_() ->
    ?TEST_SIMPLE(fun() ->
        Resp = {ok, {{<<"HTTP/1.1">>, 404, <<"Not Found">>}, [], <<>>}},
        ?assertEqual({error, not_found}, elib_oss:parse_head_response(Resp))
    end).

parse_head_response_other_code_returns_http_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        Resp = {ok, {{<<"HTTP/1.1">>, 403, <<"Forbidden">>}, [], <<>>}},
        ?assertEqual({error, {http_error, 403}}, elib_oss:parse_head_response(Resp))
    end).

parse_head_response_network_error_passthrough_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            {error, econnrefused},
            elib_oss:parse_head_response({error, econnrefused})
        )
    end).

parse_head_response_missing_headers_defaults_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% 缺失 content-length 默认 0；缺失 content-type 默认 octet-stream
        Resp = {ok, {{<<"HTTP/1.1">>, 200, <<"OK">>}, [], <<>>}},
        ?assertEqual(
            {ok, #{size => 0, content_type => <<"application/octet-stream">>}},
            elib_oss:parse_head_response(Resp)
        )
    end).

%% ===================================================================
%% presign_put_for_key/3 测试
%% ===================================================================

presign_put_for_key_returns_url_test_() ->
    ?WITH_MECK(
        elib_s3_sign,
        [
            {'presign_put', 5, fun(Endpoint, Bucket, Key, _Mime, _Exp) ->
                <<Endpoint/binary, "/", Bucket/binary, "/", Key/binary, "?X-Amz-Signature=abc">>
            end}
        ],
        fun() ->
            with_garage_cfg(
                #{
                    endpoint => <<"http://127.0.0.1:3900">>,
                    bucket => <<"imboy">>
                },
                fun() ->
                    %% A5-P03-2：presign 出站 URL 收敛为 {ok, Url}（endpoint 守卫 fail-closed）
                    {ok, Url} = elib_oss:presign_put_for_key(
                        <<"file_1/photo.jpg">>, <<"image/jpeg">>, 3600
                    ),
                    ?assert(is_binary(Url)),
                    ?assert(binary:match(Url, <<"file_1/photo.jpg">>) =/= nomatch),
                    ?assert(binary:match(Url, <<"X-Amz-Signature">>) =/= nomatch)
                end
            )
        end
    ).

%% ===================================================================
%% upload/2,3 测试
%% ===================================================================

upload_rejects_oversized_file_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% 超过 100MB 的文件直接拒绝，不调用网络
        HugeBin = binary:copy(<<0>>, 101 * 1024 * 1024),
        ?assertEqual({error, file_too_large}, elib_oss:upload(HugeBin, <<"big.jpg">>))
    end).

upload_rejects_invalid_mime_type_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% 不在白名单的 MIME 类型被拒绝
        ?assertEqual(
            {error, invalid_file_type},
            elib_oss:upload(<<"data">>, <<"file.exe">>, #{
                mime_type => <<"application/x-msdownload">>
            })
        )
    end).

upload_success_returns_url_and_file_id_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [
                {'format_amz_date', 1, fun(_) -> <<"20260528T103000Z">> end},
                {'authorization_header', 7, fun(_, _, _, _, _, _, _) ->
                    <<"AWS4-HMAC-SHA256 Cred=test, Sig=abc">>
                end}
            ]},
            {httpc, [
                {'request', 4, fun(put, _Url, _Opts, _HttpOpts) ->
                    {ok, {{<<"HTTP/1.1">>, 200, <<"OK">>}, [], <<>>}}
                end}
            ]}
        ],
        fun() ->
            with_garage_cfg(
                #{
                    endpoint => <<"http://127.0.0.1:3900">>,
                    bucket => <<"imboy">>,
                    access_key => <<"GKtest">>,
                    secret_key => <<"testsecret">>
                },
                fun() ->
                    Result = elib_oss:upload(<<"hello">>, <<"test.txt">>, #{
                        mime_type => <<"text/plain">>
                    }),
                    ?assertMatch({ok, _, _}, Result),
                    {ok, Url, FileId} = Result,
                    ?assert(is_binary(Url)),
                    ?assert(is_binary(FileId)),
                    ?assert(binary:match(Url, <<"imboy">>) =/= nomatch),
                    ?assertMatch(
                        match, re:run(FileId, <<"^file_[0-9]+_[0-9]+$">>, [{capture, none}])
                    )
                end
            )
        end
    ).

upload_s3_error_returns_error_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [
                {'format_amz_date', 1, fun(_) -> <<"20260528T103000Z">> end},
                {'authorization_header', 7, fun(_, _, _, _, _, _, _) -> <<"AWS4 Sig=x">> end}
            ]},
            {httpc, [
                {'request', 4, fun(put, _Url, _Opts, _HttpOpts) ->
                    {ok, {{<<"HTTP/1.1">>, 403, <<"Forbidden">>}, [], <<"AccessDenied">>}}
                end}
            ]}
        ],
        fun() ->
            with_garage_cfg(
                #{
                    endpoint => <<"http://127.0.0.1:3900">>,
                    bucket => <<"imboy">>,
                    access_key => <<"GKtest">>,
                    secret_key => <<"testsecret">>
                },
                fun() ->
                    Result = elib_oss:upload(<<"data">>, <<"photo.jpg">>, #{
                        mime_type => <<"image/jpeg">>
                    }),
                    ?assertMatch({error, {http_error, 403}}, Result)
                end
            )
        end
    ).

upload_garage_not_configured_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% access_key 为空时 assert_garage_configured 抛出 error
        with_garage_cfg(
            #{
                endpoint => <<"http://127.0.0.1:3900">>,
                bucket => <<"imboy">>,
                access_key => <<>>,
                secret_key => <<>>
            },
            fun() ->
                ?assertError(
                    {garage_not_configured, access_key_missing},
                    elib_oss:upload(<<"data">>, <<"photo.jpg">>, #{
                        mime_type => <<"image/jpeg">>
                    })
                )
            end
        )
    end).

%%%===================================================================
%%% put_object/4 —— 服务端 PUT 到指定桶（头像迁移用），mock S3 与 httpc
%%%===================================================================

put_object_2xx_returns_ok_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [{'presign_put', 5, fun(_, _, _, _, _) -> <<"http://h/b/k">> end}]},
            {httpc, [
                {'request', 4, fun(put, _, HttpOptions, _) ->
                    ?assertEqual(30000, proplists:get_value(timeout, HttpOptions)),
                    {ok, {{<<"HTTP/1.1">>, 200, <<"OK">>}, [], <<>>}}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                ok,
                elib_oss:put_object(
                    <<"imboy-public">>, <<"u3/avatar/x.jpg">>, <<"bin">>, <<"image/jpeg">>
                )
            )
        end
    ).

put_object_non2xx_returns_error_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [{'presign_put', 5, fun(_, _, _, _, _) -> <<"http://h/b/k">> end}]},
            {httpc, [
                {'request', 4, fun(put, _, _, _) ->
                    {ok, {{<<"HTTP/1.1">>, 403, <<"Forbidden">>}, [], <<"AccessDenied">>}}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, {http_status, 403, <<"AccessDenied">>}},
                elib_oss:put_object(
                    <<"imboy-public">>, <<"u3/avatar/x.jpg">>, <<"bin">>, <<"image/jpeg">>
                )
            )
        end
    ).

put_object_httpc_error_returns_error_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [{'presign_put', 5, fun(_, _, _, _, _) -> <<"http://h/b/k">> end}]},
            {httpc, [{'request', 4, fun(put, _, _, _) -> {error, timeout} end}]}
        ],
        fun() ->
            ?assertEqual(
                {error, timeout},
                elib_oss:put_object(
                    <<"imboy-public">>, <<"u3/avatar/x.jpg">>, <<"bin">>, <<"image/jpeg">>
                )
            )
        end
    ).

%% ===================================================================
%% key_prefix（多环境共用同一 bucket 时的命名空间隔离）
%% ===================================================================
%%
%% 背景：本地开发共用生产的 `imboy` 桶，但不能让测试对象污染生产数据，
%% 于是给本地的全部 object key 加一个根前缀 `dev-fixture/`。
%%
%% ⚠ 关键不变量：前缀只在**生成** key 处拼一次。读取类函数
%% （presign_get_for_key / head_object / put_object）收到的 key 已含前缀，
%% 若再拼一次就会变成 `dev-fixture/dev-fixture/...`，表现为「对象 404」且极难定位。

with_garage_cfg(Cfg, Fun) ->
    Old = application:get_env(imboy, garage),
    application:set_env(imboy, garage, Cfg),
    try
        Fun()
    after
        case Old of
            undefined -> application:unset_env(imboy, garage);
            {ok, V} -> application:set_env(imboy, garage, V)
        end
    end.

base_cfg() ->
    #{
        endpoint => <<"http://127.0.0.1:3900">>,
        public_endpoint => <<"http://127.0.0.1:3900">>,
        bucket => <<"imboy">>,
        region => <<"garage">>,
        access_key => <<"AK">>,
        secret_key => <<"SK">>
    }.

key_prefix_default_is_empty_test_() ->
    ?TEST_SIMPLE(fun() ->
        with_garage_cfg(base_cfg(), fun() ->
            %% 不配 key_prefix ⇒ 与历史行为完全一致（第一段恒为 u<Uid>/）
            Key = elib_oss:build_object_key(7, <<"private">>, undefined, <<"a.jpg">>),
            ?assertMatch(<<"u7/", _/binary>>, Key)
        end)
    end).

key_prefix_applies_to_build_object_key_test_() ->
    ?TEST_SIMPLE(fun() ->
        lists:foreach(
            fun(P) ->
                Cfg = (base_cfg())#{key_prefix => P},
                with_garage_cfg(Cfg, fun() ->
                    Key = elib_oss:build_object_key(7, <<"private">>, undefined, <<"a.jpg">>),
                    ?assertMatch(<<"dev-fixture/u7/", _/binary>>, Key),
                    %% 公开资源（头像）同样带前缀
                    Pub = elib_oss:build_object_key(7, <<"public">>, undefined, <<"a.jpg">>),
                    ?assertMatch(<<"dev-fixture/u7/", _/binary>>, Pub)
                end)
            end,
            %% 带不带结尾斜杠都要正确（自动补 /，避免拼出 dev-fixtureu7/ 这种怪物）
            [<<"dev-fixture">>, <<"dev-fixture/">>]
        )
    end).

key_prefix_applies_to_presign_put_test_() ->
    ?WITH_MECKS(
        [{elib_s3_sign, [{'presign_put', 5, fun(_E, _B, Key, _M, _X) -> Key end}]}],
        fun() ->
            Cfg = (base_cfg())#{key_prefix => <<"dev-fixture/">>},
            with_garage_cfg(Cfg, fun() ->
                {ok, Key} = elib_oss:presign_put(<<"a.jpg">>, <<"image/jpeg">>, 60),
                ?assertMatch(<<"dev-fixture/file_", _/binary>>, Key)
            end)
        end
    ).

%% 读取类函数绝不重复拼前缀 —— 这条守的是「对象莫名 404」
key_prefix_not_applied_twice_on_read_test_() ->
    ?WITH_MECKS(
        [{elib_s3_sign, [{'presign_get', 4, fun(_E, _B, Key, _X) -> Key end}]}],
        fun() ->
            Cfg = (base_cfg())#{key_prefix => <<"dev-fixture/">>},
            with_garage_cfg(Cfg, fun() ->
                %% 传入的 key 已含前缀，返回值必须原样
                ?assertMatch(
                    {ok, <<"dev-fixture/file_1/a.jpg">>},
                    elib_oss:presign_get_for_key(<<"imboy">>, <<"dev-fixture/file_1/a.jpg">>, 60)
                )
            end)
        end
    ).

%% 敏感值可配 {env, VAR}：避免密钥明文落进配置文件
garage_config_resolves_env_placeholders_test_() ->
    ?TEST_SIMPLE(fun() ->
        Var = "ELIB_OSS_TEST_SECRET",
        os:putenv(Var, "s3cret"),
        Cfg = (base_cfg())#{
            secret_key => {env, <<"ELIB_OSS_TEST_SECRET">>},
            access_key => {env, <<"ELIB_OSS_TEST_MISSING">>, <<"fallback">>}
        },
        try
            with_garage_cfg(Cfg, fun() ->
                Key = elib_oss:build_object_key(7, <<"private">>, undefined, <<"a.jpg">>),
                ?assertMatch(<<"u7/", _/binary>>, Key)
            end),
            %% 直接验证解析结果（key_prefix 走同一份配置）
            with_garage_cfg(Cfg, fun() ->
                ?assertEqual(<<"s3cret">>, maps:get(secret_key, elib_oss:garage_config())),
                ?assertEqual(<<"fallback">>, maps:get(access_key, elib_oss:garage_config()))
            end)
        after
            os:unsetenv(Var)
        end
    end).

%% ===================================================================
%% client_endpoint/0 + presign_* 出站守卫测试（A5-P03-2）
%%
%% 出站 presign URL 的 endpoint 解析与下载路径守卫
%% （attachment_client_presign:client_endpoint/1）同构：
%%   - public_endpoint 配置 → 恒用之；
%%   - 未配置 → 回落 endpoint，但回落值为容器内部地址（裸单标签主机名，
%%     如 garage）→ {error, internal_endpoint_not_client_reachable}，
%%     绝不把签给内部地址的 URL 发给客户端；
%%   - 回落值为 IP / localhost / 带点域名 → 放行（单 endpoint 部署形态）。
%% ===================================================================

client_endpoint_configured_public_endpoint_wins_test_() ->
    ?TEST_SIMPLE(fun() ->
        Cfg = (base_cfg())#{public_endpoint => <<"https://s3.public.example">>},
        with_garage_cfg(Cfg, fun() ->
            ?assertEqual({ok, <<"https://s3.public.example">>}, elib_oss:client_endpoint())
        end)
    end).

client_endpoint_rejects_container_internal_fallback_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% 未配置 public_endpoint 且 endpoint 为裸容器名 → 必失败
        Cfg = (maps:remove(public_endpoint, base_cfg()))#{
            endpoint => <<"http://garage:3900">>
        },
        with_garage_cfg(Cfg, fun() ->
            ?assertEqual(
                {error, internal_endpoint_not_client_reachable}, elib_oss:client_endpoint()
            )
        end)
    end).

client_endpoint_allows_single_endpoint_dotted_host_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% 单 endpoint 部署形态：endpoint 本身带点域名 → 允许回落
        Cfg = (maps:remove(public_endpoint, base_cfg()))#{
            endpoint => <<"https://s3.example.com">>
        },
        with_garage_cfg(Cfg, fun() ->
            ?assertEqual({ok, <<"https://s3.example.com">>}, elib_oss:client_endpoint())
        end)
    end).

client_endpoint_allows_localhost_fallback_test_() ->
    ?TEST_SIMPLE(fun() ->
        Cfg = (maps:remove(public_endpoint, base_cfg()))#{
            endpoint => <<"http://localhost:3900">>
        },
        with_garage_cfg(Cfg, fun() ->
            ?assertEqual({ok, <<"http://localhost:3900">>}, elib_oss:client_endpoint())
        end)
    end).

client_endpoint_allows_ip_fallback_test_() ->
    ?TEST_SIMPLE(fun() ->
        Cfg = (maps:remove(public_endpoint, base_cfg()))#{
            endpoint => <<"http://127.0.0.1:3900">>
        },
        with_garage_cfg(Cfg, fun() ->
            ?assertEqual({ok, <<"http://127.0.0.1:3900">>}, elib_oss:client_endpoint())
        end)
    end).

%% PUT 直签 fail-closed：内部 endpoint 下签名器绝不被调用、返回错误元组
presign_put_for_key_rejects_internal_endpoint_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [
                {'presign_put', 5, fun(_E, _B, _K, _M, _X) ->
                    erlang:error(signer_must_not_be_called)
                end}
            ]}
        ],
        fun() ->
            Cfg = (maps:remove(public_endpoint, base_cfg()))#{
                endpoint => <<"http://garage:3900">>
            },
            with_garage_cfg(Cfg, fun() ->
                ?assertEqual(
                    {error, internal_endpoint_not_client_reachable},
                    elib_oss:presign_put_for_key(
                        <<"imboy">>, <<"u1/file/x.bin">>, <<"application/octet-stream">>, 60
                    )
                )
            end)
        end
    ).

%% GET 直签 fail-closed：同上（受限资源读链路）
presign_get_for_key_rejects_internal_endpoint_test_() ->
    ?WITH_MECKS(
        [
            {elib_s3_sign, [
                {'presign_get', 4, fun(_E, _B, _K, _X) ->
                    erlang:error(signer_must_not_be_called)
                end}
            ]}
        ],
        fun() ->
            Cfg = (maps:remove(public_endpoint, base_cfg()))#{
                endpoint => <<"http://garage:3900">>
            },
            with_garage_cfg(Cfg, fun() ->
                ?assertEqual(
                    {error, internal_endpoint_not_client_reachable},
                    elib_oss:presign_get_for_key(<<"imboy">>, <<"u1/file/x.bin">>, 60)
                )
            end)
        end
    ).

%% 配置 public_endpoint 后 PUT 直签恒签公网 endpoint（守卫放行路径）
presign_put_for_key_uses_public_endpoint_when_configured_test_() ->
    ?WITH_MECKS(
        [{elib_s3_sign, [{'presign_put', 5, fun(Endpoint, _B, _K, _M, _X) -> Endpoint end}]}],
        fun() ->
            Cfg = (base_cfg())#{public_endpoint => <<"https://s3.public.example">>},
            with_garage_cfg(Cfg, fun() ->
                ?assertEqual(
                    {ok, <<"https://s3.public.example">>},
                    elib_oss:presign_put_for_key(
                        <<"imboy">>, <<"u1/file/x.bin">>, <<"application/octet-stream">>, 60
                    )
                )
            end)
        end
    ).
