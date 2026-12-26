-module(imboy_eunit_tmp).
-moduledoc "测试执行器可指定预先创建、独占的真实临时目录；不在共享目录创建或修改权限。".
-export([root/0, real_root/0, json_path/1]).

-include_lib("kernel/include/file.hrl").

-spec root() -> string().
root() ->
    case os:getenv("IMBOY_EUNIT_TMPDIR") of
        false -> "/tmp";
        Dir -> private_root(Dir)
    end.

-spec json_path(string()) -> string().
json_path(Prefix) ->
    Suffix = binary:encode_hex(crypto:strong_rand_bytes(12), lowercase),
    filename:join(root(), Prefix ++ "-" ++ binary_to_list(Suffix) ++ ".json").

%% 保留附件测试对 macOS /tmp -> /private/tmp 的原有处理。
-spec real_root() -> string().
real_root() ->
    case root() of
        "/tmp" ->
            case file:read_link_all("/tmp") of
                {ok, Real} -> filename:join("/", unicode:characters_to_list(Real));
                {error, _} -> "/tmp"
            end;
        Dir ->
            Dir
    end.

private_root(Dir) ->
    case filename:split(Dir) of
        ["/", Name | Rest] ->
            Path = lists:foldl(fun directory/2, "/", [Name | Rest]),
            {ok, #file_info{mode = Mode}} = file:read_link_info(Path),
            case Mode band 8#777 of
                8#700 -> Path;
                _ -> error({invalid_eunit_tmp_permissions, Path})
            end;
        _ ->
            error(invalid_eunit_tmpdir)
    end.

directory(Name, Parent) when Name =/= ".", Name =/= ".." ->
    Path = filename:join(Parent, Name),
    {ok, #file_info{type = directory}} = file:read_link_info(Path),
    Path.
