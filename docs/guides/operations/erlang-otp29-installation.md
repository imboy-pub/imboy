# 如何在 Ubuntu/Debian 上安装 Erlang/OTP 29

> Last Updated: 2026-12-11
> Status: 长期运维文档
> Scope: Ubuntu 22.04/24.04 LTS、Debian 12/13 服务器与开发机上安装 Erlang/OTP 29，供 imboy 后端编译与运行
> Related docs: `docs/guides/operations/dependencies.md`, `docs/guides/operations/deployment/day1-quickstart.md`, `.github/workflows/backend-ci.yml`
> 生产实证：2026-12-11 IMBoyProd01（Debian 12）宿主机 OTP 28 → 29.2 已按本文完成；2026-12-22 同法升级至 29.2.1，见 §2.5

## 1. 适用场景与版本说明

- **支持口径（2026-12-11 宣布）：Erlang/OTP 27 已停止支持**；支持面=**OTP 28、29 及后续新版本**。CI 阻塞编译门为 OTP **29.2.1**（精确版，PR #249 钉版）+ OTP 28 兼容门，27.3 观察门已移除。本文档面向生产/新装机的 **OTP 29** 安装与切换。
- 生产构建使用 `RELX_INCLUDE_ERTS=true`（ERTS 打包进 release），宿主机 OTP 只需满足**构建期**编译；正在运行的节点不受宿主机切换影响（release 自包含）。但生产宿主机保持与 CI 同大版本（29）最稳妥。
- 三种安装路径按推荐顺序：**源码编译**（生产推荐，版本精确可控）→ **系统 apt 包**（最快，但仓库版本通常滞后，先核对版本号）→ **kerl**（开发机多版本并存）。

## 2. 源码编译安装（生产推荐）

### 2.1 前置依赖

```bash
sudo apt update
sudo apt install -y build-essential git autoconf libncurses-dev \
  libssl-dev
```

说明：

| 包 | 用途 |
|----|------|
| `build-essential` | gcc/g++/make，编译主体 |
| `libncurses-dev` | `erl` 终端 shell 依赖 |
| `libssl-dev` | crypto/ssl 应用（IM 长连接 TLS、JWT 签名强依赖） |
| `autoconf` | 重新生成 configure 时需要 |

imboy 服务端不使用 GUI/Java/ODBC，编译时显式排除这些组件，可少装 `libwxgtk3.*-dev`、`unixodbc-dev`、default-jdk 等大依赖。

### 2.2 下载与编译

```bash
# 以 29.x 实际最新补丁版本为准，可到 https://www.erlang.org/downloads 核对
OTP_VSN=29.2.1

cd /usr/local/src
sudo curl -fLO "https://github.com/erlang/otp/releases/download/OTP-${OTP_VSN}/otp_src_${OTP_VSN}.tar.gz"
sudo tar xzf "otp_src_${OTP_VSN}.tar.gz"
cd "otp_src_${OTP_VSN}"

sudo ./configure --prefix=/usr/local/erlang-${OTP_VSN} \
  --without-wx --without-javac --without-odbc --without-jinterface --without-megaco
sudo make -j"$(nproc)"
sudo make install
```

要点：

- `--prefix` 带版本号目录：多版本并存、升级回退都只是换 symlink。
- 编译耗时与核数相关，2C4M 云主机约 10–20 分钟，属正常（2026-12-11 生产机实测：configure+make -j2+install 全程约 6 分钟）。
- 若需要重新 configure（换参数），先 `make distclean` 或直接解压干净源码。

### 2.3 接入 PATH（两种生效面，缺一不可）

生产机上 Erlang 有**两个生效面**，只改其一就会"装了新版本但部署仍在用旧版"：

1. **登录 shell**（人 SSH 进去交互、`bash -l`）：读 `/etc/profile.d/*.sh`。
2. **非登录 shell**（`ssh host 'cmd'`、CI/部署脚本远程拉起）：**不读 profile.d**，`erl` 按 `PATH` 命中 `/usr/local/bin` 下的符号链接（prefix 安装 `--prefix=/usr/local` 时 `make install` 生成 `erl -> ../lib/erlang/bin/erl` 等一组链接）。

**部署链路（`imboy-deploy.sh` 远程 `make rel`）走的是第 2 类**。版本切换的实际生效点见 §2.5。

写入 profile.d（登录 shell 用）：

```bash
# 直用版本化路径，不建 /usr/local/erlang 统一入口：
# 该名字若已被旧的真目录占用（历史手工安装），ln -sfn 不会替换目录，
# 只会把链接塞进旧目录，PATH 命中的仍是老版本（2026-09-08 生产机实踩）。
echo 'export PATH=/usr/local/erlang-'"${OTP_VSN}"'/bin:$PATH' | sudo tee /etc/profile.d/erlang.sh
source /etc/profile.d/erlang.sh
```

⚠️ 写完**必须 `cat` 回读验证**：上面这条命令依赖 `OTP_VSN` 已赋值——若在未赋值的 shell 里跑，会写入 `/usr/local/erlang-/bin`（空版本坏行，PATH 指向不存在目录）。生产机 2026-09-08 踩过，坏行静默存活 3 个月才被发现。

### 2.4 验证（勿跳过）

```bash
erl -noshell -eval 'io:format("OTP ~s / ERTS ~s~n", [erlang:system_info(otp_release), erlang:system_info(version)]), halt().'
# 期望输出：OTP 29 / ERTS 17.x.x（注意 ERTS 版本号自成序列，如 29.2.1 对应 ERTS 17.1.4）

# crypto/ssl 自检（生产 IM 必过：TLS 握手、token 签名都走这里）
erl -noshell -eval '{ok,_}=application:ensure_all_started(crypto), {ok,_}=application:ensure_all_started(ssl), io:format("crypto/ssl OK: ~p~n", [crypto:info_lib()]), halt().'
# 期望输出：crypto/ssl OK: [{<<"OpenSSL">>,...,"OpenSSL 3.x.x ..."}]
```

若 `crypto` 起不来，九成是 `libssl-dev` 没装或 configure 时没找到 OpenSSL——重装依赖后重新编译。

⚠️ **本节没亲眼看到两行期望输出之前，禁止执行 §2.5 的切换。**

⚠️ 本节命令曾在 2026-09-08~12-11 期间写成 `application:ensure_all_ok(...)`——**该函数不存在**（正确 API 是 `ensure_all_started/1`），eval 必然 `undef` 崩溃。后果：安装自检从未真正通过过，还把生产机上 crypto 实际可用的 `/usr/local/erlang-29.0.6` 误判成"破损"闲置 3 个月（2026-12-11 用正确 API 复测：crypto/ssl OK）。**自检输出必须眼见为实，不能"没报 crypto 错"就当通过**——崩溃栈里的 `undef` 指向的是命令本身的 API 名，不是 crypto。

### 2.5 切换生产机生效版本（IMBoyProd01 2026-12-11 实操记录）

前置：§2.4 验证通过 + **确认无部署正在进行**（`ps` 查 rsync/make、看 `/www/wwwroot/imboy-api/.imboy-deploy.lock` 与 `_rel/deploy.*` 时间戳；部署中途切链接会让同一轮构建混用两代 `erlc`）。

```bash
# 1) 备份当前符号链接状态（回滚依据）
ls -la /usr/local/bin/ | grep '\-> ' | grep -E 'erl|escript|epmd|dialyzer|typer|run_erl|to_erl|ct_run' \
  > /root/otp-symlink-backup-$(date +%Y%m%d).txt

# 2) 重指 /usr/local/bin 链接到新前缀（仅当新树同名目标存在才切，缺失项保持旧树兜底）
for name in erl erlc escript epmd dialyzer typer run_erl to_erl ct_run; do
  [ -x "/usr/local/erlang-${OTP_VSN}/bin/$name" ] && \
    ln -sfn "/usr/local/erlang-${OTP_VSN}/bin/$name" "/usr/local/bin/$name"
done

# 3) 修复/更新 profile.d（登录 shell 面）
echo 'export PATH=/usr/local/erlang-'"${OTP_VSN}"'/bin:$PATH' | tee /etc/profile.d/erlang.sh
cat /etc/profile.d/erlang.sh   # 回读验证（防空变量坏行）

# 4) 验证：新开 ssh 会话必须已是新版本；再跑一次 crypto/ssl 自检
ssh host 'which erl && erl -noshell -eval "io:format(\"OTP ~s / ERTS ~s~n\", [erlang:system_info(otp_release), erlang:system_info(version)]), halt()."'
```

要点与坑（2026-12-11 生产实证）：

- **正在运行的服务不受切换影响**：生产节点是自包含 release（自带 `erts-*`），进程早已映射自己的 `beam.smp`；宿主机旧 OTP 树（`/usr/local/lib/erlang`）原样保留即可。
- **不要动旧 epmd**：在跑节点的 distribution 已注册在现有 epmd 上（可能由多年前的老版本 OTP 拉起）。杀了它=切断在跑节点的分布式通道；协议跨版本兼容，新节点启动时会自动注册到现有 epmd，无需替换。
- prefix 布局的老安装（`--prefix=/usr/local`，树在 `/usr/local/lib/erlang`）多年原地升级会堆积多代 `erts-*` 目录，属正常现象；切换回滚都只操作 `/usr/local/bin` 链接。
- 回滚：按备份文件把链接改回 `../lib/erlang/bin/<name>`（相对链接），并恢复 profile.d 旧值；旧树不动即秒级回退。

## 3. apt 安装（快速可用）

```bash
sudo apt update && sudo apt install -y erlang-base erlang-dev erlang-crypto erlang-ssl erlang-asn1 erlang-public-key erlang-eunit erlang-parsetools erlang-syntax-tools erlang-dialyzer erlang-observer
erl -noshell -eval 'io:format("~s~n",[erlang:system_info(otp_release)]), halt().'
```

- 上面的应用子包是 imboy 编译（`make compile`/`make eunit`/`make dialyze`）的最小集合。
- **先核对第 2.4 节版本输出**：apt 仓库的 Erlang 通常落后官方 1–2 个大版本，如果打印出的不是 29，退回源码编译方案。
- Debian `trixie`/Ubuntu 新 LTS 的仓库版本以实际源为准，本文不预设具体小版本。

## 4. kerl 安装（开发机多版本并存）

```bash
curl -fLO https://raw.githubusercontent.com/kerl/kerl/master/kerl && chmod +x kerl && sudo mv kerl /usr/local/bin/
kerl update releases
kerl build 29.2.1 29.2.1
kerl install 29.2.1 ~/.kerl/installs/29.2.1
source ~/.kerl/installs/29.2.1/activate
```

只装到用户目录，不污染系统；`kerl deactivate` 退出。适合本机同时维护多个版本（如 OTP 28 兼容门验证与 OTP 29 现役版本并存）的场景。

## 5. 与 imboy 构建的衔接

```bash
cd /path/to/imboy
make compile     # 验证编译链
make eunit       # 验证测试链
IMBOYENV=local make run   # 本地起节点
```

常见问题：

| 现象 | 原因与处理 |
|------|-----------|
| `crypto`/`ssl` load 失败 | OpenSSL 开发头缺失或版本过老，见 2.4 排查 |
| `make rel` 产物在无 OTP 的机器起不来 | 构建时未开 `RELX_INCLUDE_ERTS=true`，或目标机 libc 与构建机不一致 |
| 编译期 `undef` 报错指向 stdlib 模块 | apt 装的 Erlang 缺应用子包，对照第 3 节清单补齐 |

## 6. 回滚方案

- 源码安装（版本化 prefix + `/usr/local/bin` 链接切换，见 §2.5）：按 `/root/otp-symlink-backup-*.txt` 把链接改回旧树（如 `ln -sfn ../lib/erlang/bin/erl /usr/local/bin/erl`），并恢复 profile.d 旧值；`/usr/local/erlang-<版本>` 目录原样保留即随时可再切。
- 彻底卸载某一版本：删除对应 `/usr/local/erlang-<版本>` 目录与 `/usr/local/src/otp_src_<版本>` 构建树即可，无系统级残留。
- apt 安装：`sudo apt remove erlang-base`（会连带依赖子包）。
- 生产节点回滚不涉及宿主机 OTP：release 内已打包 ERTS，回滚 release 目录即可（见 `docs/guides/operations/deployment/deploy-script.md`）。
