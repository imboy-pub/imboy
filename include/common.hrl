-define(APP, imboy).

% token有效期 2小时 单位秒 7200000 = 3600 * 2
-define(TOKEN_VALID, 7200).
% refreshtoken有效期 365天 单位秒 30758400 = 86400 * 356
-define(REFRESHTOKEN_VALID, 30758400).

%% BE08（R1-b-C 四约束①）：登录链须读 account_type——影子服务账号
%% （account_type=3，BE08 注册链铸造）在凭据/验证码两判定点拒绝建立会话。
-define(LOGIN_COLUMN, <<
    "id,account,mobile,password,email,\n"
    "        nickname,avatar,background,gender,region,sign,birthday,profession,school,interests,status,account_type"
>>).

-define(DEF_USER_COLUMN, <<
    "id,account,\n"
    "        nickname,avatar,background,sign,gender,region,birthday,profession,school,interests,account_type"
>>).
