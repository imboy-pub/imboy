%%%
% 错误码宏定义
%
% 设计原则：
% - 0: 成功（API 响应成功标记）
% - 4xx: 客户端错误（参数、认证、资源等）
% - 5xx: 服务端错误（服务器问题）
% - 9xx: 业务特定错误（IM 业务专用）
%
% 错误码语义参考 HTTP 状态码，便于理解。
% 重要：所有中文字符串必须使用 /utf8 后缀
%%%

%% ===================================================================
%% 成功 (0)
%% ===================================================================

-define(MSG_SUCCESS, <<"success."/utf8>>).
% 成功
-define(ERR_OK, 0).

%% ===================================================================
%% 通用错误 (1)
%% ===================================================================

%% elib_response:error/2（不带 Code 的那个重载）reply 的就是 1 —— 它是全站
%% 最常用的通用错误码，此前却从未在本文件定义（C-20 发现）。
%% 后果：错误码生成器产出的 Dart 文件缺 ERROR 常量，前端只能手工往"由脚本
%% 自动生成、请勿手动修改"的产物里补一行，于是没人再敢跑生成器 —— 生成器
%% 因此漂移了 7 个月。真源补全后手改即可撤销。

% 通用错误（未细分）
-define(ERR_ERROR, 1).

%% ===================================================================
%% 4xx 客户端错误（参考 HTTP 4xx）
%% ===================================================================

%% 400 Bad Request - 请求参数错误

% 请求参数错误
-define(ERR_BAD_REQUEST, 400).
% 参数错误
-define(ERR_INVALID_PARAM, 400).
% 参数格式错误
-define(ERR_INVALID_FORMAT, 400).
% 参数过长
-define(ERR_PARAM_TOO_LONG, 400).
%% 401 Unauthorized - 未认证

% 未认证
-define(ERR_UNAUTHORIZED, 401).
% Token 缺失
-define(ERR_TOKEN_MISSING, 401).
% Token 无效
-define(ERR_TOKEN_INVALID, 401).
% Token 已过期
-define(ERR_TOKEN_EXPIRED, 401).
%% 402 Payment Required - 保留（付费功能）

% 需要付费
-define(ERR_PAYMENT_REQUIRED, 402).
%% 403 Forbidden - 已认证但无权限

% 无权限访问
-define(ERR_FORBIDDEN, 403).
% 拒绝访问
-define(ERR_ACCESS_DENIED, 403).
%% 404 Not Found - 资源不存在

% 资源不存在
-define(ERR_NOT_FOUND, 404).
% 用户不存在
-define(ERR_USER_NOT_FOUND, 404).
% 好友不存在
-define(ERR_FRIEND_NOT_FOUND, 404).
% 群组不存在
-define(ERR_GROUP_NOT_FOUND, 404).
% 消息不存在
-define(ERR_MESSAGE_NOT_FOUND, 404).
%% 405 Method Not Allowed - 请求方法不允许

% 请求方法不允许
-define(ERR_METHOD_NOT_ALLOWED, 405).
%% 406 Not Acceptable - 内容格式不支持

% 内容格式不支持
-define(ERR_NOT_ACCEPTABLE, 406).
%% 408 Request Timeout - 请求超时

% 请求超时
-define(ERR_REQUEST_TIMEOUT, 408).
%% 409 Conflict - 资源冲突

% 资源冲突
-define(ERR_CONFLICT, 409).
% 资源已存在
-define(ERR_RESOURCE_EXISTS, 409).
% 已经是好友
-define(ERR_ALREADY_FRIENDS, 409).
% 已在群组中
-define(ERR_ALREADY_IN_GROUP, 409).
%% 410 Gone - 资源已删除

% 资源已删除
-define(ERR_GONE, 410).
%% 412 Precondition Failed - 前置条件失败

% 前置条件失败
-define(ERR_PRECONDITION_FAILED, 412).
%% 413 Payload Too Large - 请求体过大

% 请求体过大
-define(ERR_PAYLOAD_TOO_LARGE, 413).
% 文件大小超出限制
-define(ERR_FILE_SIZE_EXCEEDED, 413).
%% 415 Unsupported Media Type - 不支持的媒体类型

% 不支持的媒体类型
-define(ERR_UNSUPPORTED_MEDIA_TYPE, 415).
% 文件类型无效
-define(ERR_FILE_TYPE_INVALID, 415).
%% 422 Unprocessable Entity - 语义错误

% 请求语义错误
-define(ERR_UNPROCESSABLE_ENTITY, 422).
% 缺少必填参数
-define(ERR_MISSING_PARAM, 422).
% 参数值无效
-define(ERR_PARAM_INVALID, 422).
%% 423 Locked - 资源被锁定

% 资源被锁定
-define(ERR_LOCKED, 423).
% 账号已锁定
-define(ERR_ACCOUNT_LOCKED, 423).
% 消息撤回超时
-define(ERR_REVOKE_TIMEOUT, 409).
% R04（IMBOY-TIMEZONE-REPAIR-V1）：消息时间源缺失（accepted_at 与低可信回退
% server_ts/created_at 全部缺失/非法），撤回/编辑窗口校验 fail-closed 明确拒绝。
% 复用 500 语义（服务端数据完整性问题），payload 内 error 文本可区分场景。
-define(ERR_MSG_TIME_SOURCE_MISSING, 500).
%% 429 Too Many Requests - 请求过于频繁

% 请求过于频繁
-define(ERR_TOO_MANY_REQUESTS, 429).
% 操作过于频繁
-define(ERR_OPERATION_TOO_FREQUENT, 429).

%% ===================================================================
%% 5xx 服务端错误（参考 HTTP 5xx）
%% ===================================================================

%% 500 Internal Server Error - 服务器内部错误

% 服务器内部错误
-define(ERR_INTERNAL_SERVER_ERROR, 500).
% 服务器错误
-define(ERR_SERVER_ERROR, 500).
% 业务逻辑失败
-define(ERR_BUSINESS_FAILED, 500).
% 操作失败
-define(ERR_OPERATION_FAILED, 500).
%% 501 Not Implemented - 功能未实现

% 功能未实现
-define(ERR_NOT_IMPLEMENTED, 501).
%% 502 Bad Gateway - 网关错误

% 网关错误
-define(ERR_BAD_GATEWAY, 502).
%% 503 Service Unavailable - 服务不可用

% 服务不可用
-define(ERR_SERVICE_UNAVAILABLE, 503).
% 节点离线
-define(ERR_NODE_OFFLINE, 503).
% 集群错误
-define(ERR_CLUSTER_ERROR, 503).
%% 504 Gateway Timeout - 网关超时

% 网关超时
-define(ERR_GATEWAY_TIMEOUT, 504).
% 请求超时
-define(ERR_TIMEOUT, 504).
%% 507 Insufficient Storage - 存储空间不足

% 存储空间不足
-define(ERR_INSUFFICIENT_STORAGE, 507).

%% ===================================================================
%% 9xx 业务特定错误（IM 业务专用）
%% ===================================================================

%% 认证相关（避开 HTTP 标准码）

%% 7xx JWT 细分认证失败码（token_ds:decrypt_token 产生）。
%% MFS3-F01/F02：这两类与 401 同属认证边界，auth_ds:do_authorization
%% 以真实 HTTP 401 + envelope code 原值返回，客户端（小程序 401 单飞刷新 /
%% imboyapp shouldReLogin）据此触发统一恢复链，并按 code 细分过期与无效。
% access token 已过期（可用 refresh token 刷新）
-define(ERR_TOKEN_EXPIRED_REFRESHABLE, 705).
% token 无效/伪造/解析失败
-define(ERR_TOKEN_MALFORMED, 706).
% 不支持刷新 Token
-define(ERR_TOKEN_REFRESH_NOT_ALLOWED, 901).
% 签名验证失败
-define(ERR_SIGNATURE_INVALID, 902).
% CSRF Token 错误
-define(ERR_CSRF_TOKEN_ERROR, 903).
% 验证码错误
-define(ERR_VERIFICATION_CODE_ERROR, 904).
% 验证码过期
-define(ERR_VERIFICATION_CODE_EXPIRED, 905).
% 密码错误
-define(ERR_PASSWORD_WRONG, 906).
% 账号已禁用
-define(ERR_ACCOUNT_DISABLED, 907).
% 账号不存在
-define(ERR_ACCOUNT_NOT_EXIST, 908).
% 账号已存在
-define(ERR_ACCOUNT_ALREADY_EXISTS, 909).
% 在其他设备登录
-define(ERR_LOGIN_ELSEWHERE, 910).
%% 首启初始化相关（911-919）

% 系统已完成首启初始化
-define(ERR_SETUP_ALREADY_COMPLETED, 911).
% 首启参数无效
-define(ERR_SETUP_INVALID_PARAMS, 912).
%% 好友相关

% 不是好友
-define(ERR_NOT_FRIENDS, 920).
% 好友请求待确认
-define(ERR_FRIEND_REQUEST_PENDING, 921).
% 好友请求被拒绝
-define(ERR_FRIEND_REQUEST_REJECTED, 922).
% 好友关系已存在
-define(ERR_FRIEND_EXISTS, 923).
%% 群组相关

% 非群组成员
-define(ERR_NOT_GROUP_MEMBER, 930).
% 非群管理员
-define(ERR_NOT_GROUP_ADMIN, 931).
% 非群主
-define(ERR_NOT_GROUP_OWNER, 932).
% 群组权限不足
-define(ERR_GROUP_PERMISSION_DENIED, 933).
% 群成员已满
-define(ERR_GROUP_MEMBER_FULL, 934).
% 创建群组失败
-define(ERR_GROUP_CREATE_FAILED, 935).
%% 消息相关

% 用户离线
-define(ERR_USER_OFFLINE, 940).
% 消息发送失败
-define(ERR_MSG_SEND_FAILED, 941).
% 消息不存在
-define(ERR_MSG_NOT_FOUND, 942).
%% 文件相关

% 文件上传失败
-define(ERR_FILE_UPLOAD_FAILED, 950).
% 文件下载失败
-define(ERR_FILE_DOWNLOAD_FAILED, 951).
% 文件不存在
-define(ERR_FILE_NOT_FOUND, 952).
% 不允许的文件类型
-define(ERR_FILE_TYPE_NOT_ALLOWED, 953).
% 文件删除失败
-define(ERR_FILE_DELETE_FAILED, 955).
% 群文件存储空间已满
-define(ERR_FILE_STORAGE_FULL, 956).

%% ===================================================================
%% 相册相关错误（960-969）
%% ===================================================================

% 相册不存在
-define(ERR_ALBUM_NOT_FOUND, 960).
% 相册名称无效
-define(ERR_ALBUM_NAME_INVALID, 961).
% 相册已存在
-define(ERR_ALBUM_ALREADY_EXISTS, 962).
% 图片不存在
-define(ERR_PHOTO_NOT_FOUND, 963).
% 图片上传失败
-define(ERR_PHOTO_UPLOAD_FAILED, 964).
% 图片类型无效
-define(ERR_PHOTO_TYPE_INVALID, 965).
% 图片大小超出限制
-define(ERR_PHOTO_SIZE_EXCEEDED, 966).
% 相册权限不足
-define(ERR_ALBUM_PERMISSION_DENIED, 967).
% 已点赞该图片
-define(ERR_PHOTO_ALREADY_LIKED, 968).

%% ===================================================================
%% 工作区相关错误（980-989；双体验 v2.5.2 WP4/T7）
%% ===================================================================

% 工作区已归档（归档写守卫稳定错误码）
-define(ERR_WORKSPACE_ARCHIVED, 980).
% 团队码无效或已失效（不存在/已撤销）
-define(ERR_WORKSPACE_INVITE_INVALID, 981).
% 团队码已过期
-define(ERR_WORKSPACE_INVITE_EXPIRED, 982).

%% 频道订阅请求在任何写入前被业务规则拒绝
-define(ERR_CHANNEL_INVITATION_REQUIRED, 990).
-define(ERR_CHANNEL_PURCHASE_REQUIRED, 991).
-define(ERR_CHANNEL_JOIN_POLICY_UNAVAILABLE, 992).

%% ===================================================================
%% E2EE 密钥恢复相关错误（5000-5099）
%% ===================================================================

%% 设备传输相关（5000-5019）

% 无效的传输会话
-define(ERR_E2EE_TRANSFER_INVALID_SESSION, 5000).
% 传输会话已过期
-define(ERR_E2EE_TRANSFER_SESSION_EXPIRED, 5001).
% 传输会话不存在
-define(ERR_E2EE_TRANSFER_SESSION_NOT_FOUND, 5002).
% 无效的设备
-define(ERR_E2EE_TRANSFER_INVALID_DEVICE, 5003).
% 传输会话已被接受
-define(ERR_E2EE_TRANSFER_ALREADY_ACCEPTED, 5004).
% 无法确认传输会话
-define(ERR_E2EE_TRANSFER_CANNOT_CONFIRM, 5005).
% 发送方用户 ID 不匹配
-define(ERR_E2EE_TRANSFER_FROM_UID_NOT_MATCH, 5006).
% 接收方用户 ID 不匹配
-define(ERR_E2EE_TRANSFER_TO_UID_NOT_MATCH, 5007).
% 存在并发传输
-define(ERR_E2EE_TRANSFER_CONCURRENT, 5008).
% 会话已取消
-define(ERR_E2EE_TRANSFER_ALREADY_CANCELLED, 5009).
% 无效状态转换
-define(ERR_E2EE_TRANSFER_STATUS_INVALID, 5010).

%% 社交恢复相关（5020-5039）

% 可信联系人不存在
-define(ERR_E2EE_SOCIAL_CONTACT_NOT_FOUND, 5020).
% 可信联系人已存在
-define(ERR_E2EE_SOCIAL_CONTACT_ALREADY_EXISTS, 5021).
% 不能添加自己为可信联系人
-define(ERR_E2EE_SOCIAL_CONTACT_IS_SELF, 5022).
% 该联系人不在可信列表中
-define(ERR_E2EE_SOCIAL_CONTACT_NOT_TRUSTED, 5023).
% 密钥分片数量不足
-define(ERR_E2EE_SOCIAL_NOT_ENOUGH_SHARES, 5024).
% 密钥分片已创建
-define(ERR_E2EE_SOCIAL_SHARE_ALREADY_CREATED, 5025).
% 密钥分片不存在
-define(ERR_E2EE_SOCIAL_SHARE_NOT_FOUND, 5026).
% 无效的恢复阈值
-define(ERR_E2EE_SOCIAL_INVALID_THRESHOLD, 5027).
% 密钥恢复失败
-define(ERR_E2EE_SOCIAL_RECOVER_FAILED, 5028).
% 受托人数量超过限制
-define(ERR_E2EE_SOCIAL_TRUSTEE_LIMIT_EXCEEDED, 5029).

%% 本地备份相关（5040-5049）

% 备份密码错误
-define(ERR_E2EE_BACKUP_INVALID_PASSWORD, 5040).
% 备份文件已损坏
-define(ERR_E2EE_BACKUP_FILE_CORRUPTED, 5041).
% 备份版本不匹配
-define(ERR_E2EE_BACKUP_VERSION_MISMATCH, 5042).
% 备份校验和不匹配
-define(ERR_E2EE_BACKUP_CHECKSUM_MISMATCH, 5043).
% 备份文件过大
-define(ERR_E2EE_BACKUP_FILE_TOO_LARGE, 5044).
% 备份文件格式无效
-define(ERR_E2EE_BACKUP_INVALID_FORMAT, 5045).

%% 通用错误（5050-5099）

% 无效的密钥格式
-define(ERR_E2EE_INVALID_KEY_FORMAT, 5050).
% 密钥派生失败
-define(ERR_E2EE_KEY_DERIVATION_FAILED, 5051).
% 加密失败
-define(ERR_E2EE_ENCRYPTION_FAILED, 5052).
% 解密失败
-define(ERR_E2EE_DECRYPTION_FAILED, 5053).
% 密钥不存在
-define(ERR_E2EE_KEY_NOT_FOUND, 5054).
% 不支持的操作
-define(ERR_E2EE_OPERATION_NOT_SUPPORTED, 5055).
% 备份密码强度不足
-define(ERR_E2EE_BACKUP_PASSWORD_TOO_WEAK, 5056).

%% 自动恢复相关（5060-5079）

% 无可用恢复方式
-define(ERR_E2EE_RECOVERY_NO_OPTIONS, 5060).
% 恢复进行中
-define(ERR_E2EE_RECOVERY_IN_PROGRESS, 5061).
% 恢复失败
-define(ERR_E2EE_RECOVERY_FAILED, 5062).
% 恢复超时
-define(ERR_E2EE_RECOVERY_TIMEOUT, 5063).
% 密钥不匹配
-define(ERR_E2EE_RECOVERY_KEY_MISMATCH, 5064).

%% ===================================================================
%% 设备会话管理相关错误（5100-5199）
%% ===================================================================

% 设备会话无效
-define(ERR_DEVICE_SESSION_INVALID, 5100).
% 设备会话已被踢出
-define(ERR_DEVICE_SESSION_KICKED, 5101).
% 同类型设备已登录
-define(ERR_DEVICE_TYPE_CONFLICT, 5102).
% 设备不存在
-define(ERR_DEVICE_NOT_FOUND, 5103).
% 设备会话已过期
-define(ERR_DEVICE_SESSION_EXPIRED, 5104).

%% ===================================================================
%% 功能开关相关错误（5190-5199）
%% ===================================================================

% 功能未启用
-define(ERR_FEATURE_DISABLED, 5190).
% 插件路径不在受控插件根内（SEC-02）
-define(ERR_PLUGIN_PATH_INVALID, 5191).

%% ===================================================================
%% 群作业相关错误（5300-5399）
%% ===================================================================

% 作业不存在
-define(ERR_TASK_NOT_FOUND, 5300).
% 作业标题必填
-define(ERR_TASK_TITLE_REQUIRED, 5301).
% 作业已提交
-define(ERR_TASK_ALREADY_SUBMITTED, 5302).
% 作业分配不存在
-define(ERR_TASK_ASSIGNMENT_NOT_FOUND, 5303).
% 作业已批改
-define(ERR_TASK_ALREADY_REVIEWED, 5304).
% 作业已过期
-define(ERR_TASK_DEADLINE_PASSED, 5305).
% 作业权限不足
-define(ERR_TASK_PERMISSION_DENIED, 5306).

%% ===================================================================
%% QR 码登录相关错误（5200-5219）
%% ===================================================================

% 无效的二维码
-define(ERR_INVALID_QR_TOKEN, 5200).
% 二维码已过期
-define(ERR_QR_LOGIN_EXPIRED, 5201).
% 登录已取消
-define(ERR_QR_LOGIN_CANCELLED, 5202).
% 二维码已使用
-define(ERR_QR_LOGIN_ALREADY_USED, 5203).
% 二维码未被扫描
-define(ERR_QR_LOGIN_NOT_SCANNED, 5204).
% 设备数量达到上限
-define(ERR_QR_LOGIN_DEVICE_LIMIT, 5205).

%% ===================================================================
%% 微信登录与通用幂等错误
%% ===================================================================

-define(ERR_WECHAT_LOGIN_FAILED, 5401).
-define(ERR_WECHAT_CODE_INVALID, 5402).
-define(ERR_WECHAT_PROVIDER_UNCONFIGURED, 5403).
-define(ERR_IDEMPOTENCY_CONFLICT, 5460).
-define(ERR_IDEMPOTENCY_KEY_REQUIRED, 5461).
%% W04.b（channel-group-ux v2.2 §6.4 C1）：资源创建受理稳定错误符号。
% 同 request_id 已绑定不同规范载荷（顺序不同/重复成员不算冲突）
-define(ERR_CREATE_REQUEST_ID_CONFLICT, 5462).
% recover_only 只查未见受理——仅表示查询时未见，不证明在途请求不会迟到
-define(ERR_CREATE_NOT_ACCEPTED, 5463).
% 服务端受理年龄 >=7d：完整结果清理/不再承诺原完整 body，仅最小元信息
-define(ERR_CREATE_RECOVERY_EXPIRED, 5464).
% 资源已删除/撤权/无资格：不泄露名称成员、不复活对象（J24.c 与前两者分开）
-define(ERR_CREATE_RESOURCE_UNAVAILABLE, 5465).
% 客户端版本低于 E2EE 硬版本门（C12 / AC-25：旧端不能绕过 required E2EE 协议面）
-define(ERR_E2EE_APP_VERSION_TOO_LOW, 5070).
% 客户端版本低于生效最低版本，停开新上传会话（U-BE-04：V5 PUT register /
% direct-v1 register 共用同一 min_vsn 真源；已有会话 status/renew 不受影响，
% 按 deadline 排空）
-define(ERR_APP_VERSION_TOO_LOW, 5071).
% E2EE 收藏 v1（迁移 227 / PLAN 2026-10-24-e2ee-collect §9）：sealed 行对
% legacy 接口只读（remove 由服务端代执行墓碑；remark/add 覆盖被拒）。
-define(ERR_COLLECT_SEALED_READONLY, 5501).
% CAS 条件更新冲突（generation 不匹配且非幂等重放）
-define(ERR_COLLECT_GENERATION_CONFLICT, 5502).
% 引用附件不存在或无权引用（§7.2 存在性+授权校验失败，整单拒绝）
-define(ERR_COLLECT_ATTACH_INVALID, 5503).
% key_version 低于用户高水位（§7.2 写入门；设备须先同步密钥状态再写）
-define(ERR_COLLECT_KEY_VERSION_REJECTED, 5504).
% v1 请求参数非法（kind/kind_id/密文/引用列表越界或格式错误）
-define(ERR_COLLECT_BAD_REQUEST, 5505).
% 目标为 legacy 明文行，v1 sealed 操作不可覆盖（升级路径 T2 属 M2）
-define(ERR_COLLECT_LEGACY_CONFLICT, 5506).

%% NEW-09 paired-consumer drill (this branch is never merged): exercises the error_codes family.
-define(ERR_NEW09_DRILL, 989).

%% ===================================================================
%% 辅助函数
%% ===================================================================

%% 定义错误码到消息的映射表
-define(ERROR_MSG_MAP, #{
    0 => <<"成功"/utf8>>,
    1 => <<"操作失败"/utf8>>,
    400 => <<"请求参数错误"/utf8>>,
    401 => <<"未认证，请先登录"/utf8>>,
    402 => <<"需要付费"/utf8>>,
    403 => <<"无权限访问"/utf8>>,
    404 => <<"资源不存在"/utf8>>,
    405 => <<"方法不允许"/utf8>>,
    406 => <<"内容格式不支持"/utf8>>,
    408 => <<"请求超时"/utf8>>,
    409 => <<"资源冲突"/utf8>>,
    410 => <<"资源已删除"/utf8>>,
    412 => <<"前置条件失败"/utf8>>,
    413 => <<"请求体过大"/utf8>>,
    415 => <<"不支持的媒体类型"/utf8>>,
    422 => <<"请求语义错误"/utf8>>,
    423 => <<"资源被锁定"/utf8>>,
    429 => <<"请求过于频繁，请稍后重试"/utf8>>,
    500 => <<"服务器内部错误"/utf8>>,
    501 => <<"功能未实现"/utf8>>,
    502 => <<"网关错误"/utf8>>,
    503 => <<"服务不可用"/utf8>>,
    504 => <<"网关超时"/utf8>>,
    507 => <<"存储空间不足"/utf8>>,
    901 => <<"不支持刷新 Token"/utf8>>,
    902 => <<"签名验证失败"/utf8>>,
    903 => <<"CSRF Token 错误"/utf8>>,
    904 => <<"验证码错误"/utf8>>,
    905 => <<"验证码已过期"/utf8>>,
    906 => <<"密码错误"/utf8>>,
    907 => <<"账号已禁用"/utf8>>,
    908 => <<"账号不存在"/utf8>>,
    909 => <<"账号已存在"/utf8>>,
    910 => <<"您的账号已在其他设备登录"/utf8>>,
    911 => <<"系统已完成首启初始化"/utf8>>,
    912 => <<"首启参数无效"/utf8>>,
    920 => <<"还不是好友"/utf8>>,
    921 => <<"好友请求待确认"/utf8>>,
    922 => <<"好友请求被拒绝"/utf8>>,
    923 => <<"好友关系已存在"/utf8>>,
    930 => <<"非群组成员"/utf8>>,
    931 => <<"非群管理员"/utf8>>,
    932 => <<"非群主"/utf8>>,
    933 => <<"群组权限不足"/utf8>>,
    934 => <<"群成员已满"/utf8>>,
    935 => <<"创建群组失败"/utf8>>,
    940 => <<"用户离线，消息已存储"/utf8>>,
    941 => <<"消息发送失败"/utf8>>,
    942 => <<"消息不存在"/utf8>>,
    950 => <<"文件上传失败"/utf8>>,
    951 => <<"文件下载失败"/utf8>>,
    952 => <<"文件不存在"/utf8>>,
    953 => <<"不允许的文件类型"/utf8>>,
    954 => <<"文件大小超出限制"/utf8>>,
    955 => <<"文件删除失败"/utf8>>,
    956 => <<"群文件存储空间已满"/utf8>>,
    960 => <<"相册不存在"/utf8>>,
    961 => <<"相册名称无效"/utf8>>,
    962 => <<"相册已存在"/utf8>>,
    963 => <<"图片不存在"/utf8>>,
    964 => <<"图片上传失败"/utf8>>,
    965 => <<"图片类型无效"/utf8>>,
    966 => <<"图片大小超出限制"/utf8>>,
    967 => <<"相册权限不足"/utf8>>,
    968 => <<"已点赞该图片"/utf8>>,
    980 => <<"工作区已归档，写操作被拒绝"/utf8>>,
    981 => <<"团队码无效或已失效"/utf8>>,
    982 => <<"团队码已过期"/utf8>>,
    990 => <<"私有频道需要邀请才能订阅"/utf8>>,
    991 => <<"付费频道需要先购买"/utf8>>,
    992 => <<"该加入策略暂未开放"/utf8>>,
    5000 => <<"无效的传输会话"/utf8>>,
    5001 => <<"传输会话已过期"/utf8>>,
    5002 => <<"传输会话不存在"/utf8>>,
    5003 => <<"无效的设备"/utf8>>,
    5004 => <<"传输会话已被接受"/utf8>>,
    5005 => <<"无法确认传输会话"/utf8>>,
    5006 => <<"发送方用户 ID 不匹配"/utf8>>,
    5007 => <<"接收方用户 ID 不匹配"/utf8>>,
    5008 => <<"存在进行中的传输会话"/utf8>>,
    5009 => <<"传输会话已取消"/utf8>>,
    5010 => <<"无效的会话状态转换"/utf8>>,
    5020 => <<"可信联系人不存在"/utf8>>,
    5021 => <<"可信联系人已存在"/utf8>>,
    5022 => <<"不能添加自己为可信联系人"/utf8>>,
    5023 => <<"该联系人不在可信列表中"/utf8>>,
    5024 => <<"密钥分片数量不足"/utf8>>,
    5025 => <<"密钥分片已创建"/utf8>>,
    5026 => <<"密钥分片不存在"/utf8>>,
    5027 => <<"无效的恢复阈值"/utf8>>,
    5028 => <<"密钥恢复失败"/utf8>>,
    5029 => <<"受托人数量超过限制"/utf8>>,
    5040 => <<"备份密码错误"/utf8>>,
    5041 => <<"备份文件已损坏"/utf8>>,
    5042 => <<"备份版本不匹配"/utf8>>,
    5043 => <<"备份校验和不匹配"/utf8>>,
    5044 => <<"备份文件过大"/utf8>>,
    5045 => <<"备份文件格式无效"/utf8>>,
    5050 => <<"无效的密钥格式"/utf8>>,
    5051 => <<"密钥派生失败"/utf8>>,
    5052 => <<"加密失败"/utf8>>,
    5053 => <<"解密失败"/utf8>>,
    5054 => <<"密钥不存在"/utf8>>,
    5055 => <<"不支持的操作"/utf8>>,
    5056 => <<"备份密码强度不足"/utf8>>,
    5060 => <<"无可用恢复方式"/utf8>>,
    5061 => <<"恢复进行中，请稍后"/utf8>>,
    5062 => <<"密钥恢复失败"/utf8>>,
    5063 => <<"恢复操作超时"/utf8>>,
    5064 => <<"密钥不匹配，请重新获取"/utf8>>,
    5100 => <<"设备会话无效"/utf8>>,
    5101 => <<"设备会话已被踢出，请重新登录"/utf8>>,
    5102 => <<"同类型设备已登录，请确认是否踢出旧设备"/utf8>>,
    5103 => <<"设备不存在"/utf8>>,
    5104 => <<"设备会话已过期"/utf8>>,
    5190 => <<"功能未启用"/utf8>>,
    5070 => <<"客户端版本过低，请升级后再使用加密功能"/utf8>>,
    5300 => <<"作业不存在"/utf8>>,
    5301 => <<"作业标题必填"/utf8>>,
    5302 => <<"作业已提交，无法修改"/utf8>>,
    5303 => <<"作业分配不存在"/utf8>>,
    5304 => <<"作业已批改，无法修改"/utf8>>,
    5305 => <<"作业已过期，无法提交"/utf8>>,
    5306 => <<"无权限操作此作业"/utf8>>,
    5401 => <<"微信登录失败"/utf8>>,
    5402 => <<"微信登录凭证无效或已使用"/utf8>>,
    5403 => <<"登录服务未配置"/utf8>>,
    5460 => <<"请求与幂等键已绑定内容冲突"/utf8>>,
    5461 => <<"缺少幂等键"/utf8>>,
    5501 => <<"该收藏已启用端到端加密，请升级客户端后操作"/utf8>>,
    5502 => <<"收藏已在其他设备修改，请刷新后重试"/utf8>>,
    5503 => <<"收藏附件校验失败（不存在或无权引用）"/utf8>>,
    5504 => <<"加密密钥版本过旧，请先完成密钥同步"/utf8>>,
    5505 => <<"收藏请求参数非法"/utf8>>,
    5506 => <<"该收藏为历史明文记录，请取消收藏后重新收藏以启用加密"/utf8>>
}).
