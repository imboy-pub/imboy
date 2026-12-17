-module(enterprise_webhook_handler).

%%%
% R09（IMBOY_Internal_API_ROOT）：重复 webhook 配置语义清理后的薄委托壳。
%
% 历史：INT-12/13/23/32（/api/internal/v1/webhook*）曾由本模块独立实现 App 域
% 配置/重放/列表/测试投递语义，与 BE11 的 INT-52..55 system 腿
% （enterprise_webhook_system_handler、/api/internal/v1/integration/webhook*）
% 及 enterprise_webhook_logic 的 App 分支并存；R04 删除了 ib_int_ 域后，
% internal 面唯一的调用来源即 ibs_ 集成系统，双套语义随之收敛为一套。
%
% 现语义：四条旧路径与四条 integration 路径共用
% enterprise_webhook_system_handler 的单一实现（配置 upsert/secret_once、
% CURSOR-V2 投递列表、重放、测试投递、幂等分区与审计同事务）。本模块只保留
% init/2 委托给 system handler：静态引用/历史单测仍可指向旧入口，产品路由
% （imboy_router）两族都绑定到 system handler。
%
% 旧 App 域配置代码（configure_application_tx 等）仍保留在
% enterprise_webhook_logic 供历史 App 域事件源/worker 执行路径使用
%%%

-behaviour(cowboy_rest).

-export([init/2]).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State) ->
    enterprise_webhook_system_handler:init(Req0, State).
