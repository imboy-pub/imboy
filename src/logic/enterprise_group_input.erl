-module(enterprise_group_input).

%%%
% enterprise_group_input 是 EPGZ-03 Workspace 企业群 use case（INT-04 创建 /
% INT-20 改角色 / INT-05 幂等添加成员 / INT-18 更新）的入参解析与校验层。
%
% 从 enterprise_group_logic 原样迁出（文件行数棘轮：既超限文件只许缩）：
% 纯函数、不触库、不读 Ctx；错误统一 {error, Detail}，稳定码逐字不变。
% 调用方：enterprise_group_logic（create_group_tx / update_group_tx /
% set_member_roles_tx / mutate_members）。
%%%

-export([
    parse_create_input/1,
    parse_update_input/1,
    parse_roles_input/1,
    parse_member_list/1
]).

-define(MAX_TITLE_LEN, 200).
-define(MAX_INTRODUCTION_LEN, 2000).
-define(MAX_MEMBERS, 200).

%% OA 可分配的角色集合（migration 00000001 group_member.role 注释：
%%   0 未定义 1 普通成员 2 嘉宾 3 管理员 4 群主 5 副群主）。
%% 4（群主）**不开放给 OA**——群主转让走人类/管理端流程；
%% 0（未定义）不是有效角色。显式枚举即白名单（表外值一律 invalid_request）。
-define(ASSIGNABLE_ROLES, [1, 2, 3, 5]).

%% ===================================================================
%% 创建 / 更新 / 角色 / 成员列表的入参解析
%% ===================================================================

-spec parse_create_input(map()) -> {ok, map()} | {error, term()}.
parse_create_input(Input) ->
    WsId = maps:get(workspace_id, Input, undefined),
    Title = maps:get(title, Input, undefined),
    Members = maps:get(members, Input, undefined),
    OwnerExt0 = maps:get(owner_external_user_id, Input, undefined),
    Intro = maps:get(introduction, Input, <<>>),
    case is_integer(WsId) andalso WsId > 0 of
        false ->
            {error, invalid_workspace_id};
        true ->
            case
                is_binary(Title) andalso
                    byte_size(Title) > 0 andalso
                    byte_size(Title) =< ?MAX_TITLE_LEN
            of
                false ->
                    {error, invalid_title};
                true ->
                    case validate_member_batch(Members) of
                        ok ->
                            OwnerExt =
                                case OwnerExt0 of
                                    undefined -> hd(Members);
                                    _ -> OwnerExt0
                                end,
                            check_owner_and_intro(OwnerExt, Members, Intro, WsId, Title);
                        %% 校验失败（空列表/超限/非列表/元素非法）→ 稳定
                        %% invalid_request（§15 stable code），绝不 case_clause
                        %% 落 500（F3 F-05：members:[] 曾炸 internal_error）。
                        {error, Detail} ->
                            {error, Detail}
                    end
            end
    end.

-spec check_owner_and_intro(binary(), [binary()], binary(), integer(), binary()) ->
    {ok, map()} | {error, term()}.
check_owner_and_intro(OwnerExt, Members, Intro, WsId, Title) ->
    case lists:member(OwnerExt, Members) of
        false ->
            {error, owner_not_in_members};
        true ->
            case is_binary(Intro) andalso byte_size(Intro) =< ?MAX_INTRODUCTION_LEN of
                true ->
                    {ok, #{
                        workspace_id => WsId,
                        title => Title,
                        members => Members,
                        owner_ext => OwnerExt,
                        introduction => Intro
                    }};
                false ->
                    {error, invalid_introduction}
            end
    end.

-spec parse_update_input(map()) ->
    {ok, undefined | binary(), undefined | binary()} | {error, term()}.
parse_update_input(Input) ->
    Title = maps:get(title, Input, undefined),
    Intro = maps:get(introduction, Input, undefined),
    case {Title, Intro} of
        {undefined, undefined} ->
            {error, empty_update};
        _ ->
            case valid_title(Title) andalso valid_introduction(Intro) of
                true -> {ok, Title, Intro};
                false -> {error, invalid_group_meta}
            end
    end.

-spec valid_title(undefined | binary()) -> boolean().
valid_title(undefined) ->
    true;
valid_title(T) when is_binary(T) ->
    byte_size(T) > 0 andalso byte_size(T) =< ?MAX_TITLE_LEN;
valid_title(_) ->
    false.

-spec valid_introduction(undefined | binary()) -> boolean().
valid_introduction(undefined) ->
    true;
valid_introduction(I) when is_binary(I) ->
    byte_size(I) =< ?MAX_INTRODUCTION_LEN;
valid_introduction(_) ->
    false.

-spec parse_roles_input(term()) ->
    {ok, [{binary(), integer()}]} | {error, term()}.
parse_roles_input(Roles) when is_list(Roles), length(Roles) > 0 ->
    case length(Roles) =< ?MAX_MEMBERS of
        false ->
            {error, too_many_roles};
        true ->
            parse_roles_each(Roles, [])
    end;
parse_roles_input(Roles) when is_list(Roles) ->
    {error, empty_roles};
parse_roles_input(_) ->
    {error, roles_not_list}.

-spec parse_roles_each([term()], [{binary(), integer()}]) ->
    {ok, [{binary(), integer()}]} | {error, term()}.
parse_roles_each([], Acc) ->
    {ok, lists:reverse(Acc)};
parse_roles_each([#{external_user_id := Ext, role := Role} | Rest], Acc) when
    is_binary(Ext), Ext =/= <<>>, is_integer(Role)
->
    case lists:member(Role, ?ASSIGNABLE_ROLES) of
        true -> parse_roles_each(Rest, [{Ext, Role} | Acc]);
        false -> {error, {role_not_assignable, Role}}
    end;
parse_roles_each(_Bad, _Acc) ->
    {error, invalid_role_entry}.

-spec parse_member_list(term()) -> {ok, [binary()]} | {error, term()}.
parse_member_list(Members) when is_list(Members), length(Members) > 0 ->
    case validate_member_batch(Members) of
        ok ->
            {ok, Members};
        {error, _} = Err ->
            Err
    end;
parse_member_list(Members) when is_list(Members) ->
    {error, empty_members};
parse_member_list(_) ->
    {error, members_not_list}.

-spec validate_member_batch(term()) -> ok | {error, term()}.
validate_member_batch(Members) when is_list(Members) ->
    case length(Members) of
        0 ->
            {error, empty_members};
        N when N > ?MAX_MEMBERS ->
            {error, too_many_members};
        _ ->
            validate_each_external(Members)
    end;
validate_member_batch(_) ->
    {error, members_not_list}.

-spec validate_each_external([binary()]) -> ok | {error, term()}.
validate_each_external([]) ->
    ok;
validate_each_external([E | Rest]) ->
    case is_binary(E) andalso byte_size(E) > 0 andalso byte_size(E) =< 256 of
        true ->
            validate_each_external(Rest);
        false ->
            {error, invalid_external_id}
    end.
