-module(attachment_download_handler).
-moduledoc "附件下载票据兑换入口（V3 下载直连）：逐请求重验票据 → Backend 直签 presigned GET 信封".
%%%
%% V3 下载直连收口（B01 冻结合同 §1/§2）：
%%   * GET/HEAD 逐请求 attach_logic:download_mint 重验（票据 verify +
%%     authorize 全量 ACL + 直签 mint——兑换=一次 mint，TTL=ordinary 120s）；
%%   * 验签通过 → 200 标准信封 payload={"url": <S3 presigned GET>,
%%     "expires_at": <unix 秒>, "method": "GET"}；客户端 credentials omit
%%     直连 S3，不再 302 到边缘 /edge（本端点不再调用 Edge，Edge 路径
%%     失去消费者；Edge 本体退役归 B13 清理批）；
%%   * disk 目标：直连链只承载 S3 → 404 隐藏拒绝；
%%   * 拒绝 → 403（不区分无权限/不存在以外的细节）；
%%   * 受控响应一律 cache-control: private, no-store。
-export([init/2]).

init(Req, State) ->
    Reply =
        case cowboy_req:method(Req) of
            <<"GET">> -> serve(Req);
            <<"HEAD">> -> serve(Req);
            _ -> cowboy_req:reply(405, #{}, Req)
        end,
    {ok, Reply, State}.

serve(Req) ->
    Query = cowboy_req:parse_qs(Req),
    Ticket = proplists:get_value(<<"ticket">>, Query, <<>>),
    case attach_logic:download_mint(Ticket) of
        {ok, Url, ExpiresAt} when is_binary(Url), is_integer(ExpiresAt) ->
            Req1 = cowboy_req:set_resp_header(
                <<"cache-control">>, <<"private, no-store">>, Req
            ),
            case cowboy_req:method(Req) of
                <<"HEAD">> ->
                    cowboy_req:reply(200, private_headers(), <<>>, Req1);
                _ ->
                    elib_response:success(
                        Req1,
                        #{
                            <<"url">> => Url,
                            <<"expires_at">> => ExpiresAt,
                            <<"method">> => <<"GET">>
                        },
                        "success."
                    )
            end;
        _ ->
            %% 统一 403 隐藏（含 disk 目标 / 无权限 / 不存在 / 票据无效）。
            cowboy_req:reply(403, private_headers(), Req)
    end.

private_headers() ->
    #{
        <<"cache-control">> => <<"private, no-store">>,
        <<"x-content-type-options">> => <<"nosniff">>,
        <<"content-security-policy">> => <<"sandbox">>
    }.
