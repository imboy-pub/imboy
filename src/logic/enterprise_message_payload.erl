-module(enterprise_message_payload).

-moduledoc "企业 OA 代发消息的 payload 构造（text / file / image / link_card / business_action_card）与 wire origin 解析。".

%% V3-23 企业频道通道（INT-50）与 OA 代发共用：调用方经
%% enterprise_message_logic:build_payload/5,6 进入（App/human 薄壳在该模块）。
-export([build_payload/6]).

-define(MAX_CONTENT_BYTES, 4000).
-define(MAX_URL_LEN, 2048).
-define(ORIGIN_KIND, <<"enterprise_application">>).

build_payload(Conn, Ctx, Input, SenderKind, SenderUid, Extra) ->
    case maps:get(msg_type, Input, undefined) of
        <<"text">> ->
            Content = maps:get(content, Input, undefined),
            case
                is_binary(Content) andalso byte_size(Content) > 0 andalso
                    byte_size(Content) =< ?MAX_CONTENT_BYTES
            of
                true ->
                    Payload = #{
                        <<"content">> => Content,
                        <<"text">> => Content,
                        <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
                    },
                    {ok, <<"text">>, Payload};
                false ->
                    {error, {<<"invalid_request">>, invalid_content}}
            end;
        <<"file">> ->
            with_confirmed_attachment(Conn, Ctx, Input, SenderKind, SenderUid, <<"file">>, Extra);
        <<"image">> ->
            with_confirmed_attachment(Conn, Ctx, Input, SenderKind, SenderUid, <<"image">>, Extra);
        <<"link_card">> ->
            build_link_card(Ctx, Input, SenderKind, SenderUid, Extra);
        <<"business_action_card">> ->
            build_business_action_card(Ctx, Input, SenderKind, SenderUid, Extra);
        _ ->
            {error, {<<"invalid_request">>, invalid_msg_type}}
    end.

%% BE08（surgery A.2 :309 改法，F-6）：附件定位按认证来源作用域分支。
%% system 模式附件必须由**同一来源系统** confirm（防跨来源资源引用）；
%% 失败语义两分支同形（not_found → resource_not_found，不泄露存在性）。
%% R08（IMBOY_Internal_API_ROOT）：application_id 只在 application 分支内读取
%% —— ibs_ Ctx 没有该键（R04 后唯一认证域），无条件读取会 badarg → 500，
%% 令系统腿 file/image 消息不可用。
-spec find_confirmed_source_tx(any(), map(), integer(), binary()) ->
    {ok, map()} | {error, not_found}.
find_confirmed_source_tx(Conn, Ctx, OrgId, ObjectKey) ->
    case maps:get(source_kind, Ctx, application) of
        integration_system ->
            enterprise_asset_repo:find_confirmed_system_tx(
                Conn, OrgId, maps:get(source_id, Ctx), ObjectKey
            );
        _ ->
            enterprise_asset_repo:find_confirmed_tx(
                Conn, OrgId, maps:get(application_id, Ctx), ObjectKey
            )
    end.

with_confirmed_attachment(Conn, Ctx, Input, SenderKind, SenderUid, Key, Extra) ->
    ObjectKey = maps:get(object_key, Input, undefined),
    case is_binary(ObjectKey) andalso ObjectKey =/= <<>> of
        true ->
            OrgId = maps:get(organization_id, Ctx),
            %% RUN01-CI-SYNC B1-W18：来源作用域分支在本模块本地包装
            %% find_confirmed_source_tx/4（BE08 A.2；上接 repo 的
            %% find_confirmed_system_tx/4 与 find_confirmed_tx/4）。
            %% 误写远程模块限定导致 xref undefined call +
            %% dialyzer missing-or-unexported-function 告警
            %% （CI run 47486313824），改回本地包装调用。
            case find_confirmed_source_tx(Conn, Ctx, OrgId, ObjectKey) of
                {ok, Att} ->
                    Att0 = #{
                        <<"file_id">> => maps:get(<<"id">>, Att),
                        <<"object_key">> => ObjectKey,
                        <<"name">> => maps:get(<<"name">>, Att, <<>>),
                        <<"size">> => maps:get(<<"size">>, Att, 0),
                        <<"mime_type">> => maps:get(<<"mime_type">>, Att, <<>>)
                    },
                    %% image 的宽高可选透传（整数>0 才携带；不回显非法值）
                    Att1 =
                        case Key of
                            <<"image">> ->
                                maps:merge(
                                    Att0,
                                    maps:from_list(
                                        [
                                            {K, V}
                                         || {K, V} <-
                                                [
                                                    {<<"width">>,
                                                        maps:get(width, Input, undefined)},
                                                    {<<"height">>,
                                                        maps:get(height, Input, undefined)}
                                                ],
                                            is_integer(V),
                                            V > 0
                                        ]
                                    )
                                );
                            _ ->
                                Att0
                        end,
                    Payload = #{
                        Key => Att1,
                        <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
                    },
                    {ok, Key, Payload};
                {error, not_found} ->
                    {error, {<<"resource_not_found">>, file_not_confirmed}}
            end;
        false ->
            {error, {<<"invalid_request">>, object_key_required}}
    end.

%% 链接卡片：title 1..200；url 必填带 host ≤2048；description/thumb 可选。
build_link_card(Ctx, Input, SenderKind, SenderUid, Extra) ->
    case card_text(Input, title, <<"title">>, 200) of
        {ok, Title} ->
            case link_card_url(Input, SenderKind) of
                {ok, Url} ->
                    Card0 = #{<<"title">> => Title, <<"url">> => Url},
                    Card1 = optional_text(Card0, description, Input, <<"description">>, 2000),
                    Card2 = optional_url(Card1, thumb, Input, <<"thumb">>),
                    Payload = #{
                        <<"link_card">> => Card2,
                        <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
                    },
                    {ok, <<"link_card">>, Payload};
                {error, _} = E ->
                    E
            end;
        {error, _} = E ->
            E
    end.

%% 业务操作卡片：title/action_type 必填；url/description/thumb 可选；
%% action_params 可选 object（序列化 ≤ MAX_CONTENT_BYTES）。
build_business_action_card(Ctx, Input, SenderKind, SenderUid, Extra) ->
    case card_text(Input, title, <<"title">>, 200) of
        {ok, Title} ->
            case card_text(Input, action_type, <<"action_type">>, 100) of
                {ok, ActionType} ->
                    Card0 = #{
                        <<"title">> => Title,
                        <<"action_type">> => ActionType
                    },
                    case optional_url(Input, url) of
                        {ok, Url} ->
                            finish_business_action_card(
                                Ctx, Input, SenderKind, SenderUid, Card0#{<<"url">> => Url}, Extra
                            );
                        undefined ->
                            finish_business_action_card(
                                Ctx, Input, SenderKind, SenderUid, Card0, Extra
                            );
                        {error, _} = E ->
                            E
                    end;
                {error, _} = E ->
                    E
            end;
        {error, _} = E ->
            E
    end.

finish_business_action_card(Ctx, Input, SenderKind, SenderUid, Card1, Extra) ->
    Card2 = optional_text(Card1, description, Input, <<"description">>, 2000),
    Card3 = optional_url(Card2, thumb, Input, <<"thumb">>),
    case action_params(Input) of
        {ok, undefined} ->
            Payload = #{
                <<"business_action_card">> => Card3,
                <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
            },
            {ok, <<"business_action_card">>, Payload};
        {ok, Params} ->
            Payload = #{
                <<"business_action_card">> => Card3#{<<"action_params">> => Params},
                <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
            },
            {ok, <<"business_action_card">>, Payload};
        {error, Detail} ->
            {error, {<<"invalid_request">>, Detail}}
    end.

card_text(Input, Key, Bin, MaxLen) ->
    V = maps:get(Key, Input, undefined),
    case is_binary(V) andalso byte_size(V) > 0 andalso byte_size(V) =< MaxLen of
        true -> {ok, V};
        false -> {error, {<<"invalid_request">>, {invalid_field, Bin}}}
    end.

optional_text(Card, Key, Input, Bin, MaxLen) ->
    case maps:get(Key, Input, undefined) of
        V when is_binary(V), byte_size(V) > 0, byte_size(V) =< MaxLen ->
            Card#{Bin => V};
        _ ->
            %% 可选键：缺省或形状非法一律「不带」（不写垃圾值进 payload；
            %% 必填键才走硬失败）
            Card
    end.

link_card_url(Input, <<"system">>) ->
    case required_url(Input, url) of
        {ok, Url} when byte_size(Url) =< ?MAX_URL_LEN ->
            case uri_string:parse(Url) of
                #{scheme := Scheme, host := Host} = Uri when
                    (Scheme =:= <<"http">> orelse Scheme =:= <<"https">>), byte_size(Host) > 0
                ->
                    case maps:is_key(userinfo, Uri) of
                        true -> {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}};
                        false -> {ok, Url}
                    end;
                _ ->
                    {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}}
            end;
        {ok, _} ->
            {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}};
        {error, _} = Error ->
            Error
    end;
link_card_url(Input, _) ->
    required_url(Input, url).

required_url(Input, Key) ->
    case maps:get(Key, Input, undefined) of
        V when is_binary(V) ->
            case valid_url(V) of
                ok -> {ok, V};
                {error, _} = E -> E
            end;
        _ ->
            {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}}
    end.

optional_url(Card, Key, Input, Bin) ->
    case maps:get(Key, Input, undefined) of
        V when is_binary(V), byte_size(V) > 0, byte_size(V) =< ?MAX_URL_LEN ->
            case valid_url(V) of
                ok -> Card#{Bin => V};
                _ -> Card
            end;
        _ ->
            Card
    end.

optional_url(Input, Key) ->
    case maps:get(Key, Input, undefined) of
        undefined ->
            undefined;
        V when is_binary(V), byte_size(V) > 0, byte_size(V) =< ?MAX_URL_LEN ->
            case valid_url(V) of
                ok -> {ok, V};
                {error, _} = E -> E
            end;
        _ ->
            {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}}
    end.

action_params(Input) ->
    case maps:get(action_params, Input, undefined) of
        undefined ->
            {ok, undefined};
        V when is_map(V) ->
            try
                Encoded = jsone:encode(V),
                case byte_size(Encoded) =< ?MAX_CONTENT_BYTES of
                    true -> {ok, V};
                    false -> {error, action_params_too_large}
                end
            catch
                _:_ -> {error, invalid_action_params}
            end;
        _ ->
            {error, invalid_action_params}
    end.

%% url 校验（SPEC §5 A2：带 host ≤2048，上限口径同 project_channel_logic
%% ?MAX_URL_LEN=2048）：scheme ∈ http|https 且 host 非空。
valid_url(Url) ->
    case binary:split(Url, <<"://">>) of
        [Scheme, Rest] when Scheme =:= <<"http">>; Scheme =:= <<"https">> ->
            case host_of(Rest) =/= <<>> of
                true -> ok;
                false -> {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}}
            end;
        _ ->
            {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}}
    end.

host_of(Rest) ->
    case binary:split(Rest, <<"/">>) of
        [HostOnly] -> HostOnly;
        [Host, _Path] -> Host;
        _ -> <<>>
    end.

%% BE08 wire origin（contract draft §C.1，FL04 对齐）：
%%   system 态 = {kind=integration_system, integration_system_id,
%%                sender_kind=system, system_display_name=注册值快照}
%%   —— 无 application_id 键、无 sender_user_id 键（键不存在强于键为 null，
%%   与 A.3 拒绝纪律同构；FL04 SystemMessageOrigin.isWellFormed 同义）。
%%   application/human 态逐字节不变（kind=enterprise_application）。
%% system_display_name 是服务端发送事务内取的注册受控值快照（system_sender
%% 读取），调用方不可逐请求伪造（ADR-05 纪律）。
%% BE07：ibs_ 域 Human 代发 wire origin（ADR-05 human 语义 + 来源归属——
%% 消息行 from_id=该 Human；origin 行 sender_kind=human + integration_system_id；
%% 无 application_id 键。FL04 对该组合现渲染 fail-closed（合同 §C.2 前向
%% 防御解析保留），扩展归 FL04 收尾卡。
origin(#{source_kind := integration_system, source_id := SysId}, <<"human">>, SenderUid, _Extra) ->
    #{
        <<"kind">> => <<"integration_system">>,
        <<"integration_system_id">> => SysId,
        <<"sender_kind">> => <<"human">>,
        <<"sender_user_id">> => SenderUid
    };
origin(_Ctx, <<"system">>, _SenderUid, Extra) when is_map(Extra) ->
    #{
        <<"kind">> => <<"integration_system">>,
        <<"integration_system_id">> => maps:get(integration_system_id, Extra),
        <<"sender_kind">> => <<"system">>,
        <<"system_display_name">> => maps:get(display_name, Extra)
    };
origin(Ctx, SenderKind, SenderUid, _Extra) ->
    AppId = maps:get(application_id, Ctx),
    Base = #{
        <<"kind">> => ?ORIGIN_KIND,
        <<"application_id">> => AppId,
        <<"sender_kind">> => SenderKind
    },
    case SenderKind of
        <<"human">> when is_integer(SenderUid) ->
            Base#{<<"sender_user_id">> => SenderUid};
        _ ->
            Base
    end.
