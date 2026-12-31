#!/usr/bin/env escript
%%! -noshell +Bd
%%%
%% V3-07 最小外部内容 Worker（独立 OS 进程，S3-only 合同 §5.4/§7）：
%%   * 任务文件路径经 argv 传入；任务体为 base64(term_to_binary(Task))，
%%     文件由调用方以 0600 短存（凭据不进 ps 参数表）；
%%   * 正文只在本进程内存流动：Range GET 流块 ≤256KiB，无全对象缓存；
%%   * 复用生产规则/回执模块（attachment_content_worker:scan_stream、
%%     attachment_content_receipt:issue、eb_asset_content:sniff）；
%%   * 结果写 <任务文件>.out（单行 base64(term_to_binary(Result))）；
%%     BEAM 主节点只读该有界小文件，绝不触碰正文（BEAM=0）；
%%   * 任一失败以非零退出，调用方 fail-closed，不回退 BEAM 读。
%% Task 字段：ebin/code_paths/endpoint/ak/sk/bucket/region/object_key/
%%           attempt_key/mime/deadline_ms/secret
%%!
main([TaskFile | _]) ->
    try
        {ok, _} = application:ensure_all_started(inets),
        {ok, _} = application:ensure_all_started(crypto),
        {ok, _} = application:ensure_all_started(ssl),
        {ok, Encoded0} = file:read_file(TaskFile),
        Task = binary_to_term(base64:decode(strip_nl(Encoded0))),
        add_worker_paths(Task),
        code:add_patha(binary_to_list(maps:get(ebin, Task))),
        Cfg = #{
            endpoint => maps:get(endpoint, Task),
            container => maps:get(bucket, Task),
            access_key => maps:get(ak, Task),
            secret_key => maps:get(sk, Task),
            region => maps:get(region, Task, <<"garage">>)
        },
        ObjectKey = maps:get(object_key, Task),
        Deadline = erlang:monotonic_time(millisecond) + maps:get(deadline_ms, Task, 600000),
        ReadFun = range_read_fun(Cfg, ObjectKey),
        Result = process(Task, ReadFun, Deadline),
        Out = base64:encode(term_to_binary(Result)),
        ok = file:write_file(TaskFile ++ ".out", Out),
        halt(0)
    catch
        Class:Reason:_Stack ->
            Err = base64:encode(term_to_binary({error, {worker_crash, Class, Reason}})),
            _ = file:write_file(TaskFile ++ ".out", Err),
            halt(1)
    end;
main(_) ->
    halt(2).

%% Digest verification needs only OTP and the application ebin. Keep the
%% original search order for MIME scans and split development builds.
add_worker_paths(#{action := verify_expected, ebin := Ebin} = Task) ->
    case filelib:is_regular(filename:join(Ebin, <<"elib_s3_sign.beam">>)) of
        true -> ok;
        false -> add_dependency_paths(Task)
    end;
add_worker_paths(Task) ->
    add_dependency_paths(Task).

add_dependency_paths(Task) ->
    [code:add_patha(binary_to_list(P)) || P <- lists:reverse(maps:get(code_paths, Task, []))],
    ok.

process(
    #{
        action := verify_expected,
        expected_sha256 := Sha,
        expected_size := Size,
        binding := Binding
    },
    ReadFun,
    Deadline
) ->
    Bounded = fun(Offset, Len) ->
        Limit = min(Len, Size - Offset + 1),
        case ReadFun(Offset, Limit) of
            {ok, Bytes} when byte_size(Bytes) > Size - Offset -> {error, content_size_mismatch};
            Other -> Other
        end
    end,
    case attachment_content_worker:digest_stream(Bounded, Deadline) of
        {ok, #{sha256 := Sha, size := Size}} -> {ok, #{integrity_binding => Binding}};
        {ok, _} -> {error, content_digest_mismatch};
        {error, _} = Error -> Error
    end;
process(Task, ReadFun, Deadline) ->
    ObjectKey = maps:get(object_key, Task),
    Mime = maps:get(mime, Task),
    case
        attachment_content_worker:scan_stream(
            ReadFun, fun eb_asset_content:sniff/2, Mime, Deadline
        )
    of
        {ok, #{sha256 := Sha, size := Size}} ->
            Receipt = attachment_content_receipt:issue(
                #{
                    attempt_key => maps:get(attempt_key, Task),
                    object_key => ObjectKey,
                    sha256 => Sha,
                    size => Size,
                    mime => Mime,
                    verdict => <<"pass">>
                },
                maps:get(secret, Task)
            ),
            {ok, #{sha256 => Sha, size => Size, receipt => Receipt}};
        {error, R} ->
            {error, R}
    end.

strip_nl(B) -> binary:replace(B, <<"\n">>, <<>>, [global]).

%% Worker 内 ReadChunkFun：presign GET + Range（Range 不在 presign 签名内，
%% S3 允许附加）。与 eb_asset_direct:read_fun_from_snapshot/1 语义逐项一致；
%% 正文只进本进程。
range_read_fun(Cfg, ObjectKey) ->
    fun(Offset, Len) ->
        Url = elib_s3_sign:presign_signed_url_at(
            <<"GET">>,
            maps:get(endpoint, Cfg),
            maps:get(container, Cfg),
            ObjectKey,
            [],
            calendar:universal_time(),
            300,
            Cfg
        ),
        case
            httpc:request(
                get,
                {binary_to_list(Url), [
                    {"range", io_lib:format("bytes=~B-~B", [Offset, Offset + Len - 1])}
                ]},
                [{timeout, 30000}, {autoredirect, false}],
                [{body_format, binary}]
            )
        of
            {ok, {{_, S, _}, _, Body}} when S >= 201, S < 300 -> {ok, Body};
            {ok, {{_, 200, _}, _, Body}} ->
                case Offset < byte_size(Body) of
                    true ->
                        End = min(Offset + Len, byte_size(Body)),
                        {ok, binary:part(Body, Offset, End - Offset)};
                    false ->
                        eof
                end;
            {ok, {{_, 416, _}, _, _}} ->
                eof;
            {ok, {{_, S, _}, _, _}} ->
                {error, {storage_status, S}};
            {error, R} ->
                {error, R}
        end
    end.
