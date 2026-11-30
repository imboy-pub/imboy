%%% Internal edge authorization: never expose storage locations to the asset API.
-module(eb_edge_asset_port).

-callback check_download(integer(), integer(), integer()) -> ok | {error, term()}.
%% Only the authenticated edge authorization response may receive this URL.
-callback presign_download(integer(), integer(), integer()) -> {ok, binary()} | {error, term()}.
%% V3 下载直连：Backend 直签（客户端 endpoint，60s），返回合同信封
%% {url, expires_at(unix 秒), method}——仅鉴权链通过后的 API 响应可携带。
-callback presign_download_client(integer(), integer(), integer()) ->
    {ok, map()} | {error, term()}.
