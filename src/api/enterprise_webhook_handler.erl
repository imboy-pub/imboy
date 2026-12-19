-module(enterprise_webhook_handler).

%%%
% /api/internal/v1/webhook* 薄委托壳：init/2 委托 enterprise_webhook_system_handler
% （ibs_ 集成系统是 internal 面唯一调用来源；配置 upsert/secret_once、
% CURSOR-V2 投递列表、重放、测试投递、幂等分区与审计同事务均由 system
% handler 单一实现，/api/internal/v1/integration/webhook* 与本模块旧路径同实现）。
%%%

-behaviour(cowboy_rest).

-export([init/2]).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State) ->
    enterprise_webhook_system_handler:init(Req0, State).
