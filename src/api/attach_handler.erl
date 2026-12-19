-module(attach_handler).

%%%
% 附件 presigned URL 生成接口
% 供 Flutter 客户端获取 Garage S3 直传 URL
%
% GET /v1/attachment/presign?filename=x.jpg&mime_type=image/jpeg&expires=3600
% 响应: { put_url, object_key, expires_at }
%   附加 &method=multipart 时响应多一个 upload_url（指向本端点、query 带
%   object_key/mime_type）：客户端以 multipart/form-data（文件字段名 file）
%   POST 上传，之后照旧 confirm 落库。大文件流式、带原生上传进度回调，
%   适合 wx.uploadFile 等无法自设 PUT Content-Type 的环境。
% POST /v1/attachment/upload?object_key=...&mime_type=...  multipart/form-data
%   流式收文件 → 临时文件 → 转入 Garage；不做任何落库（confirm 是唯一真源）
%%%
-behaviour(cowboy_rest).

-export([init/2]).

-include("log.hrl").
-include("error_code.hrl").
-include("common.hrl").

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Method = cowboy_req:method(Req0),
    Req1 =
        case Action of
            presign -> presign(Method, Req0, State);
            confirm -> confirm(Method, Req0, State);
            view_url -> view_url(Method, Req0, State);
            upload -> upload(Method, Req0, State);
            _ -> Req0
        end,
    {ok, Req1, State}.

%% @doc GET /v1/attachment/presign?filename=x.jpg&mime_type=image/jpeg
%% 生成绑定当前 uid 的上传 presigned PUT URL
-spec presign(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
presign(<<"GET">>, Req0, State) ->
    Uid = auth_ds:current_uid(State),
    Qs = cowboy_req:parse_qs(Req0),
    %% V5 恢复合同（02 §12）：operation=register（缺省，旧行为）| status | renew
    Operation = proplists:get_value(<<"operation">>, Qs, <<"register">>),
    presign_operation(Operation, Uid, Qs, Req0, State);
presign(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

%% V5：status 只读回查，不返回任何上传能力；响应 Cache-Control: no-store。
presign_operation(<<"status">>, Uid, Qs, Req0, _State) ->
    IdOrKey = proplists:get_value(
        <<"client_upload_id">>,
        Qs,
        proplists:get_value(<<"object_key">>, Qs, undefined)
    ),
    case IdOrKey of
        undefined ->
            elib_response:error(
                Req0, <<"缺少 client_upload_id 或 object_key"/utf8>>, ?ERR_BAD_REQUEST
            );
        _ ->
            case attachment_ds:status_lookup(IdOrKey) of
                {ok, Row} ->
                    reauthorize_status(Uid, Row, Req0);
                {error, not_found} ->
                    %% 跨主体不泄露存在性：404
                    elib_response:error(Req0, <<"not found"/utf8>>, ?ERR_NOT_FOUND);
                {error, _} ->
                    elib_response:error(Req0, <<"service unavailable">>, ?ERR_SERVICE_UNAVAILABLE)
            end
    end;
%% V5：renew —— 仅 registered 且未过绝对 deadline；同 key 重签，
%% 不延长 deadline；终态 409；与 GC 共锁由 fn_v5_register_pending 路径保证。
presign_operation(<<"renew">>, Uid, Qs, Req0, _State) ->
    IdOrKey = proplists:get_value(
        <<"client_upload_id">>,
        Qs,
        proplists:get_value(<<"object_key">>, Qs, undefined)
    ),
    case IdOrKey of
        undefined ->
            elib_response:error(
                Req0, <<"缺少 client_upload_id 或 object_key"/utf8>>, ?ERR_BAD_REQUEST
            );
        _ ->
            case attachment_ds:status_lookup(IdOrKey) of
                {ok,
                    #{<<"creator_user_id">> := Uid, <<"session_state">> := <<"registered">>} = Row} ->
                    Key = maps:get(<<"object_key">>, Row),
                    Bucket = maps:get(<<"bucket">>, Row),
                    Scope = maps:get(<<"scope">>, Row),
                    %% 能力过期而 session 未过期才可同 key 重签
                    reauthorize_renew(Key, Bucket, Scope, Uid, Row, Req0);
                {ok, #{<<"creator_user_id">> := Other}} when Other =/= Uid ->
                    elib_response:error(Req0, <<"not found"/utf8>>, ?ERR_NOT_FOUND);
                {ok, #{<<"session_state">> := Terminal}} when
                    Terminal =:= <<"confirmed">>;
                    Terminal =:= <<"rejected">>;
                    Terminal =:= <<"expired">>;
                    Terminal =:= <<"delete_intent">>;
                    Terminal =:= <<"deleted">>
                ->
                    elib_response:error(
                        Req0,
                        <<"session terminal, retry with new upload"/utf8>>,
                        ?ERR_CONFLICT
                    );
                {error, not_found} ->
                    elib_response:error(Req0, <<"not found"/utf8>>, ?ERR_NOT_FOUND);
                {error, _} ->
                    elib_response:error(Req0, <<"service unavailable">>, ?ERR_SERVICE_UNAVAILABLE)
            end
    end;
%% 缺省 register：登记先行、失败关闭（AC01）
presign_operation(<<"register">>, Uid, Qs, Req0, _State) ->
    do_presign_register(Uid, Qs, Req0);
presign_operation(_, _Uid, _Qs, Req0, _State) ->
    elib_response:error(Req0, <<"不支持的操作"/utf8>>, ?ERR_BAD_REQUEST).

do_presign_register(Uid, Qs, Req0) ->
    %% V3：&method=multipart 的 upload_url **停签发**（multipart BEAM 入口
    %% 410 退役，T51）——在 presign 登记之前即按升级错误返回（不给任何
    %% upload 能力，不触发 pending 登记）；put_url 主路径不受影响。
    case proplists:get_value(<<"method">>, Qs, <<"put">>) of
        <<"multipart">> ->
            Req1 = cowboy_req:set_resp_header(
                <<"cache-control">>, <<"private, no-store">>, Req0
            ),
            elib_response:error_with_status(
                Req1,
                ?ERR_GONE,
                <<"multipart_upload_retired">>,
                #{
                    <<"retry_action">> => <<"upgrade_direct_v1">>,
                    <<"upgrade">> => <<"/api/v1/attachment/direct/register">>
                },
                ?ERR_GONE
            );
        _ ->
            %% U-BE-04：低于生效最低版本的客户端停开**新** V5 PUT 会话（426 +
            %% upgrade 信封，先于任何登记/签发，fail-closed 不给 URL）；
            %% status/renew 不经此门——已有会话按 deadline 排空不受影响。
            case gate_new_upload_session(Req0) of
                ok ->
                    do_presign_register_(Uid, Qs, Req0);
                {blocked, ReqBlocked} ->
                    ReqBlocked
            end
    end.

%% U-BE-04/U-BE-05：新上传会话硬版本门。判定复用 app_version_logic:min_vsn_gate/2
%% （与 E2EE 硬门、check/3 升级提示同一 min_vsn 真源）；判定链异常一律
%% fail-closed（judge_error → 503，不签发任何上传能力）。被拒响应只含
%% 版本/升级指引元数据，无 put_url、无凭据。
gate_new_upload_session(Req0) ->
    Vsn = cowboy_req:header(<<"vsn">>, Req0, undefined),
    Cos = cowboy_req:header(<<"cos">>, Req0, <<>>),
    case app_version_logic:safe_min_vsn_gate(Vsn, Cos) of
        allow ->
            ok;
        {block, MinVsn} ->
            {blocked,
                elib_response:error_with_status(
                    Req0,
                    426,
                    <<"app_version_too_low"/utf8>>,
                    #{
                        <<"retry_action">> => <<"upgrade_client">>,
                        <<"min_vsn">> => MinVsn,
                        <<"upgrade">> => <<"/api/v1/app_version/check">>
                    },
                    ?ERR_APP_VERSION_TOO_LOW
                )};
        judge_error ->
            {blocked,
                elib_response:error(
                    Req0,
                    <<"版本判定不可用，请稍后重试"/utf8>>,
                    ?ERR_SERVICE_UNAVAILABLE
                )}
    end.

do_presign_register_(Uid, Qs, Req0) ->
    FileName = proplists:get_value(<<"filename">>, Qs, <<"file">>),
    MimeType = proplists:get_value(<<"mime_type">>, Qs, <<"application/octet-stream">>),
    Scope = proplists:get_value(<<"scope">>, Qs, <<"private">>),
    ScopeRef = proplists:get_value(<<"scope_ref">>, Qs, undefined),
    ClientUploadId = proplists:get_value(<<"client_upload_id">>, Qs, undefined),
    Result =
        case {proplists:get_value(<<"sha256">>, Qs), proplists:get_value(<<"size">>, Qs)} of
            {undefined, undefined} ->
                attach_logic:presign(Uid, FileName, MimeType, Scope, ScopeRef, ClientUploadId);
            {Sha, Size} ->
                attach_logic:presign(
                    Uid, FileName, MimeType, Scope, ScopeRef, ClientUploadId, Sha, Size
                )
        end,
    case Result of
        {error, invalid_receipt} ->
            elib_response:error(Req0, <<"invalid sha256 or size">>, ?ERR_BAD_REQUEST);
        {error, receipt_conflict} ->
            elib_response:error_with_status(
                Req0, 409, <<"upload receipt conflict">>, ?ERR_CONFLICT
            );
        {ok, Data0} ->
            elib_response:success(Req0, Data0, "success.");
        {error, invalid_file_type} ->
            elib_response:error(Req0, <<"不支持的文件类型"/utf8>>, ?ERR_BAD_REQUEST);
        {error, invalid_client_upload_id} ->
            %% V5 幂等键形状门：client_upload_id 必须 UUID（否则 uuid 列参数
            %% 打崩池内 epgsql 连接，dead_connection 连锁 503）。
            elib_response:error(Req0, <<"client_upload_id 必须是 UUID"/utf8>>, ?ERR_BAD_REQUEST);
        {error, forbidden} ->
            elib_response:error(Req0, <<"无权向该范围上传"/utf8>>, ?ERR_FORBIDDEN);
        {error, historical_location_unverified} ->
            reupload_required(Req0);
        {error, session_not_renewable} ->
            reupload_required(Req0);
        {error, session_expired} ->
            elib_response:error_with_status(
                Req0, 410, <<"session expired, reupload_new_session">>, ?ERR_GONE
            );
        {error, registration_failed} ->
            %% AC01：登记失败/提交未知——503，无 URL；同 ID 重试可恢复
            elib_response:error(
                Req0,
                <<"登记未完成，请使用同一 client_upload_id 重试"/utf8>>,
                ?ERR_SERVICE_UNAVAILABLE
            );
        {error, internal_endpoint_not_client_reachable} ->
            %% A5-P03-2：storage endpoint 非客户端可达（public_endpoint 未配
            %% 且内部 endpoint 为容器地址）——503，无 URL，不外发内部地址。
            elib_response:error(
                Req0,
                <<"storage public endpoint unavailable">>,
                ?ERR_SERVICE_UNAVAILABLE
            )
    end.

%% status 回查授权：仅登记主体本人可读；他主体 404（不泄露存在性）
reauthorize_status(Uid, Row, Req0) ->
    case attach_logic:reauthorize_upload_session(Uid, Row) of
        ok -> status_response(Uid, Row, Req0);
        {error, _} -> elib_response:error(Req0, <<"not found">>, ?ERR_NOT_FOUND)
    end.

status_response(Uid, #{<<"creator_user_id">> := Uid} = Row, Req0) ->
    Expires = maps:get(<<"upload_expires_at">>, Row, undefined),
    Deadline = maps:get(<<"session_deadline">>, Row, undefined),
    State = maps:get(<<"session_state">>, Row, <<"registered">>),
    SessionState =
        case {Expires, Deadline} of
            {E, D} when is_binary(E), is_binary(D), State =:= <<"registered">> ->
                %% 能力与 deadline 都未到 → registered；能力过而 deadline 未到 → 可续
                State;
            _ ->
                State
        end,
    LocationKnown = lists:all(
        fun(K) -> is_binary(maps:get(K, Row, null)) end,
        [
            <<"storage_driver">>,
            <<"storage_namespace">>,
            <<"storage_container">>,
            <<"storage_locator_sha256">>
        ]
    ),
    CanResume = State =:= <<"registered">> andalso LocationKnown,
    Data = #{
        <<"client_upload_id">> => maps:get(<<"client_upload_id">>, Row, undefined),
        <<"object_key">> => maps:get(<<"object_key">>, Row),
        <<"session_state">> => SessionState,
        <<"session_deadline">> => Deadline,
        <<"upload_expires_at">> => Expires,
        <<"can_resume">> => CanResume,
        <<"retry_action">> =>
            case State =:= <<"registered">> andalso not LocationKnown of
                true -> <<"reupload_new_session">>;
                false -> retry_action(State)
            end
    },
    Req1 = cowboy_req:set_resp_header(<<"cache-control">>, <<"no-store">>, Req0),
    elib_response:success(Req1, Data, "success.");
status_response(_Uid, _Row, Req0) ->
    elib_response:error(Req0, <<"not found"/utf8>>, ?ERR_NOT_FOUND).

reauthorize_renew(Key, Bucket, Scope, Uid, Row, Req0) ->
    case attach_logic:reauthorize_upload_session(Uid, Row) of
        ok ->
            case attachment_storage:session_location(Key) of
                {ok, I} when is_map(I) ->
                    renew_authorized(Key, Bucket, Scope, Uid, Row, I, Req0);
                _ ->
                    reupload_required(Req0)
            end;
        {error, _} ->
            elib_response:error(Req0, <<"not found">>, ?ERR_NOT_FOUND)
    end.

reupload_required(Req0) ->
    elib_response:error_with_status(
        Req0, 409, <<"historical_location_unverified: reupload_new_session">>, ?ERR_CONFLICT
    ).

renew_authorized(Key, _Bucket, _Scope, Uid, Row, Snapshot, Req0) ->
    %% V5 renew（02 §143）：min(now+TTL, deadline) 为新到期，单调持久提交后
    %% 按 register 冻结位置快照直接签 S3 presigned PUT（C10：业务网关能力
    %% 签发与 gateway 正文的唯一正文通道同步退役——PUT 直达 Garage）。
    Deadline = maps:get(<<"session_deadline">>, Row, undefined),
    NowSec = erlang:system_time(second),
    DeadlineSec =
        case Deadline of
            undefined -> 0;
            _ -> unix_seconds(Deadline)
        end,
    case NowSec >= DeadlineSec of
        true ->
            elib_response:error(
                Req0,
                <<"session expired, reupload required"/utf8>>,
                ?ERR_GONE
            );
        false ->
            NewExpiry = min(NowSec + 3600, DeadlineSec),
            Mime = declared_mime(Row),
            case attachment_ds:renew_capability(Key, Uid, NewExpiry) of
                {ok, #{committed_expires_at := Committed}} ->
                    Ttl = max(1, Committed - NowSec),
                    case attachment_storage:presign_put_snapshot(Snapshot, Mime, Ttl) of
                        {ok, PutUrl} ->
                            Data = #{
                                <<"put_url">> => PutUrl,
                                <<"object_key">> => Key,
                                <<"transport">> => <<"s3_put">>,
                                %% 已提交的绝对到期（历次最晚），非本地现算
                                <<"expires_at">> => Committed,
                                <<"can_resume">> => true,
                                <<"retry_action">> => <<"resume_same_key">>
                            },
                            Req1 = cowboy_req:set_resp_header(
                                <<"cache-control">>, <<"no-store">>, Req0
                            ),
                            elib_response:success(Req1, Data, "success.");
                        {error, _} ->
                            elib_response:error(
                                Req0, <<"service unavailable"/utf8>>, ?ERR_SERVICE_UNAVAILABLE
                            )
                    end;
                {error, not_renewable} ->
                    elib_response:error(
                        Req0, <<"session not renewable"/utf8>>, ?ERR_CONFLICT
                    );
                {error, _} ->
                    elib_response:error(
                        Req0, <<"service unavailable"/utf8>>, ?ERR_SERVICE_UNAVAILABLE
                    )
            end
    end.

%% 声明 mime 取自登记冻结快照（旧行 NULL 回退 application/octet-stream）；
%% 不可信客户端输入不参与 renew 能力构造。
declared_mime(Row) ->
    case maps:get(<<"upload_registration">>, Row, undefined) of
        #{<<"declaration">> := #{<<"mime">> := M}} when is_binary(M), byte_size(M) > 0 -> M;
        _ -> <<"application/octet-stream">>
    end.

retry_action(<<"registered">>) -> <<"resume_same_id">>;
retry_action(<<"confirmed">>) -> <<"none">>;
retry_action(_) -> <<"none">>.

unix_seconds(Bin) when is_binary(Bin) ->
    try
        calendar:rfc3339_to_system_time(binary_to_list(Bin), [{unit, second}])
    catch
        _:_ -> 0
    end;
unix_seconds(_) ->
    0.

%% V3：maybe_upload_url/4 已随 multipart 入口停签发退役（410 升级错误，
%% 见 upload/3）——不再由请求 Host 派生 multipart upload_url。

%% @doc POST /v1/attachment/confirm
%% body: { object_key, file_hash256, mime_type, size }（旧客户端 md5 双读兼容）
%% 客户端 PUT 直传成功后回调，落库附件元数据
-spec confirm(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
confirm(<<"POST">>, Req0, State) ->
    Uid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    ObjectKey = maps:get(<<"object_key">>, PostVals, <<>>),
    Scope = maps:get(<<"scope">>, PostVals, <<"private">>),
    ScopeRef = maps:get(<<"scope_ref">>, PostVals, undefined),
    case attach_logic:confirm(Uid, ObjectKey, Scope, ScopeRef, PostVals) of
        {ok, Data} ->
            elib_response:success(Req0, Data, "success.");
        {error, forbidden_key} ->
            elib_response:error(Req0, <<"非法对象归属"/utf8>>, ?ERR_BAD_REQUEST);
        {error, historical_location_unverified} ->
            reupload_required(Req0);
        {error, forbidden} ->
            elib_response:error(Req0, <<"无权向该范围上传"/utf8>>, ?ERR_FORBIDDEN);
        {error, upload_not_supported} ->
            elib_response:error(Req0, <<"该资源类型暂不支持上传"/utf8>>, ?ERR_BAD_REQUEST);
        {error, invalid_key} ->
            elib_response:error(Req0, <<"非法对象键"/utf8>>, ?ERR_BAD_REQUEST);
        {error, object_not_found} ->
            elib_response:error(Req0, <<"对象不存在或未完成上传"/utf8>>, ?ERR_BAD_REQUEST);
        {error, file_too_large} ->
            elib_response:error(Req0, <<"文件超过大小限制"/utf8>>, ?ERR_BAD_REQUEST);
        {error, invalid_file_type} ->
            elib_response:error(Req0, <<"不支持的文件类型"/utf8>>, ?ERR_BAD_REQUEST);
        {error, unsupported_cipher} ->
            %% fail-closed：宁可拒绝 confirm，也不把密文对象落成「明文」
            elib_response:error(Req0, <<"不支持的附件加密套件"/utf8>>, ?ERR_BAD_REQUEST);
        {error, content_not_pinned} ->
            %% 未登记内容摘要的会话不能确认。
            elib_response:error(
                Req0, <<"请先通过 presign 登记 sha256 和 size 后重新上传"/utf8>>, ?ERR_BAD_REQUEST
            );
        {error, content_hash_mismatch} ->
            %% 真实字节与登记 pin 快照不一致：拒绝确认
            elib_response:error(Req0, <<"对象内容与登记快照不一致"/utf8>>, ?ERR_BAD_REQUEST);
        {error, scope_conflict} ->
            elib_response:error(Req0, <<"确认请求与既有附件范围冲突"/utf8>>, ?ERR_FORBIDDEN);
        {error, cipher_conflict} ->
            elib_response:error(Req0, <<"确认请求与既有附件加密形态冲突"/utf8>>, ?ERR_FORBIDDEN);
        {error, confirm_conflict} ->
            elib_response:error(Req0, <<"会话已确认且不可变更"/utf8>>, ?ERR_BAD_REQUEST);
        {error, attachment_anchor_required} ->
            elib_response:error(Req0, <<"群附件缺少消息锚点"/utf8>>, ?ERR_BAD_REQUEST);
        {error, _Reason} ->
            elib_response:error(Req0, <<"附件落库失败"/utf8>>, ?ERR_BAD_REQUEST)
    end;
confirm(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

%% @doc GET /v1/attachment/view_url?object_key=xxx
%% 签发短时下载 presigned GET URL（替代 bucket 公开读）
-spec view_url(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
view_url(<<"GET">>, Req0, State) ->
    Uid = auth_ds:current_uid(State),
    Qs = cowboy_req:parse_qs(Req0),
    case proplists:get_value(<<"object_key">>, Qs, <<>>) of
        <<>> ->
            elib_response:error(Req0, <<"缺少 object_key"/utf8>>, ?ERR_BAD_REQUEST);
        ObjectKey ->
            case view_url_for_surface(State, Uid, ObjectKey) of
                {ok, Url, ExpiresAt} ->
                    %% V3 下载直连：载荷 = 既有 url 键 + expires_at（unix 秒，
                    %% B01 冻结合同 §1）；受控响应不落缓存。
                    Req1 = cowboy_req:set_resp_header(
                        <<"cache-control">>, <<"private, no-store">>, Req0
                    ),
                    elib_response:success(
                        Req1,
                        #{
                            <<"url">> => Url,
                            <<"expires_at">> => ExpiresAt,
                            <<"method">> => <<"GET">>
                        },
                        "success."
                    );
                {error, forbidden} ->
                    %% fail-closed：非归属或归属校验失败，拒绝签发下载 URL
                    elib_response:error(Req0, <<"无权访问该附件"/utf8>>, ?ERR_BAD_REQUEST)
            end
    end;
view_url(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

%% ===================================================================
%% POST /v1/attachment/upload — multipart/form-data 流式直传（已停用）
%% ===================================================================

%% @doc V3（B01 §4 / B10 / T51）：multipart BEAM 流式直传入口**停签发**——
%% 上传正文零过主 BEAM 与 direct-v1（staging PUT 直连 S3 + 服务端 Copy）
%% 冲突，旧客户端得到明确升级错误（410 + error code），不再流式接收正文。
%% 代码本体随 Edge 清理批（B13）退役；presign &method=multipart 的
%% upload_url 签发同步停止。
-spec upload(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
upload(<<"POST">>, Req0, _State) ->
    Req1 = cowboy_req:set_resp_header(<<"cache-control">>, <<"private, no-store">>, Req0),
    elib_response:error_with_status(
        Req1,
        ?ERR_GONE,
        <<"multipart_upload_retired">>,
        #{
            <<"retry_action">> => <<"upgrade_direct_v1">>,
            <<"upgrade">> => <<"/api/v1/attachment/direct/register">>
        },
        ?ERR_GONE
    );
upload(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

%% V3 下载直连：两种 surface 均返回 {ok, Url, ExpiresAt}（每次调用=mint）。
view_url_for_surface(#{surface := web_human}, Uid, Key) ->
    attach_logic:web_view_url_with_expiry(Uid, Key);
view_url_for_surface(_, Uid, Key) ->
    attach_logic:view_url_with_expiry(Uid, Key).
