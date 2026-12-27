---
name: gamescope
description: 通过Groot在gamescope虚拟屏幕容器中托管游戏与图形应用时使用
---

# Gamescope 虚拟屏幕容器

当用户要求在独立虚拟屏幕容器中启动、查看、冻结挂起（暂停释放算力）、恢复或停止单机游戏、模拟器、Steam 游戏及第三方多窗口桌面 GUI 应用时，使用本 skill。容器窗口的上下屏切换、分屏与画中画编排归属 `sway` skill，网页渲染归属 `chrome` skill。

## 核心隔离模型与职责边界

- 统一通过 Groot 服务端的 `gamescope` 命名空间（`start`、`list`、`signal`、`stop`）执行，调用前按需检索最新工具签名。
- **一容器一虚拟屏幕一窗口**：每个受管实例在内部创建隔离的嵌套显示环境，无论目标应用派生多少子进程或弹出多少启动器、对话框窗口，均在容器内部合成压平，对外仅向 Sway 暴露唯一一个顶层窗口，彻底解耦应用与外部窗口管理器的依赖。
- **固定窗口类名绑定**：实例名称 `name`（`1`–`64` 位 ASCII 字母、数字、点、下划线或连字符，以字母或数字开头）会自动映射为固定 `windowClass` 值 `groot-gamescope-<name>`。启动后窗口默认静默进入 Sway 的 `backstage` 后台，随后可直接将该 `windowClass` 作为 `target` 交给 `sway` 模块切播上屏。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `gamescope` 段）**：
  - `binary`：可执行文件路径，默认 `/usr/games/gamescope`。
  - `swaySocketPath` / `waylandDisplay` / `x11Display`：可选覆盖的宿主显示连接参数，留空时自动探测当前活动 Sway 会话。
  - `defaultOutputWidth` / `defaultOutputHeight`：容器外部输出分辨率默认值，分别为 `1920` 与 `1080`（有效范围 `64`–`16384`）。
  - `defaultHideCursorMs`：无操作自动隐藏内部光标延迟，默认 `1500` 毫秒（范围 `0`–`600000`，设为 `0` 时不启用）。
  - `maxInstances` / `maxLogLines` / `stopTimeout`：并发活动实例上限默认 `32`（范围 `1`–`256`），每个实例环形日志缓存默认 `128` 行（范围 `8`–`2000`），优雅退出等待超时默认 `5s`。
- **启动容器（`start`）**：
  - 必填 `name` 与内部目标程序 `command`，可选 `args`（最多 `256` 项）、工作目录 `cwd` 与环境变量映射 `env`（最多 `256` 项标准标识符键名；容器身份窗口类标记由服务端强制写入，不可被覆盖）。
  - 显示与超分参数：可选内部渲染分辨率 `innerWidth` / `innerHeight` 与外部分辨率 `outputWidth` / `outputHeight`；缩放模式 `scaler` 默认 `auto`（可选 `auto`、`integer`、`fit`、`fill`、`stretch`）；滤镜 `filter` 默认 `linear`（可选 `linear`、`nearest`、`fsr`、`nis`、`pixel`，低分辨率游戏升频可设为 `fsr` 并配合 `0`–`20` 的 `sharpness`）；可选帧率上限 `fpsLimit` 与失焦帧率 `unfocusedFpsLimit`（范围 `1`–`1000`）。
  - 行为开关：原生 Wayland 客户端需将 `exposeWayland` 设为 `true`（默认 `false`）；`forceFullscreen` 默认 `true`、`borderless` 默认 `true`、`steamIntegration` 默认 `false`；宿主后端 `backend` 默认 `sdl`（可选 `sdl`、`wayland`、`auto`）。
  - `replace` 默认 `false`（同名活动实例已存在时返回 `409`；设为 `true` 时先安全停止旧实例再重启）；`waitWindowMs` 默认 `5000` 毫秒（范围 `0`–`30000`，事件驱动等待窗口出现在 Sway 中并返回 `conId`，若进程在此期间异常退出则立即附带最新日志报错）。
- **查询、冻结与停止（`list` / `signal` / `stop`）**：
  - `list` 的 `includeExited` 与 `includeLogs` 默认均为 `false`，平时仅返回当前存活实例的紧凑状态；排查启动崩溃时再按需开启。
  - `signal` 对整棵容器及子孙进程树递归执行 `freeze`（挂起暂停占用）或 `resume`（无缝恢复运行）；`stop`（`force` 默认 `false`）会自动先解冻再递归清理整棵进程树，防止残留孤儿进程。

## 本机已安装游戏启动约定

当用户直接点名打开以下本机游戏时，禁止调用各自目录下耦合了已下线旧桌面环境与旧虚拟声卡的 `bin/launch` 包装脚本，统一按下列参数直接通过 `start` 拉起容器，再将生成的 `windowClass` 交给 `sway` 模块切播上屏：

- **《塞尔达传说：时之笛》（Triforce 原生重制版）**：
  - `name` 固定设为 `ocarina`（对应 `windowClass` 为 `groot-gamescope-ocarina`）。
  - `command` 设为 `/home/yjgbg/.local/share/triforce/game/bin/triforce`，`cwd` 设为 `/home/yjgbg/.local/share/triforce/game`。
  - `args` 依次传入 `--user` 与 `/home/yjgbg/.local/share/triforce/user`。
  - `exposeWayland` 设为 `true`；`env` 中将 `HOS_FULLSCREEN`、`HOS_LOG_FILE`、`HOOKSHOT_NO_UPDATE_CHECK` 均设为 `1`，并将 `SDL_AUDIODRIVER` 设为 `pulseaudio`。
- **《塞尔达传说：旷野之息》（Cemu Wii U 增强版）**：
  - `name` 固定设为 `botw`（对应 `windowClass` 为 `groot-gamescope-botw`）。若刚切换过新的无线手柄，启动前可先通过本机脚本环境执行 `/home/yjgbg/.local/share/cemu-botw/bin/controller.ts` 刷新手柄映射文件。
  - `command` 设为 `/home/yjgbg/.local/share/cemu-botw/bin/cemu-run`，`cwd` 设为 `/home/yjgbg/.local/share/cemu-botw/data`。
  - `args` 依次传入 `--mlc`、`/home/yjgbg/.local/share/cemu-botw/data/mlc01`、`--game`、`/home/yjgbg/.local/share/cemu-botw/data/Games/Base Games/The Legend of Zelda Breath of the Wild [ALZJ01]/code/U-King.rpx` 以及 `--fullscreen`。
  - `exposeWayland` 保持 `false`（走容器内置 XWayland 以规避 Cemu 在原生 Wayland 下的初始画布尺寸缺陷）；`env` 中将 `CEMU_HOME` 设为 `/home/yjgbg/.local/share/cemu-botw`，并将 `CEMU_GDK_BACKEND` 设为 `x11`。
- **《胡闹厨房》（Overcooked，Steam 已安装游戏，AppID `448510`）**：
  - `name` 设为 `overcooked`（对应 `windowClass` 为 `groot-gamescope-overcooked`），`steamIntegration` 设为 `true`。
  - `command` 设为 `/usr/games/steam`，`args` 依次传入 `-applaunch` 与 `448510`。
- **手柄大屏版哔哩哔哩客户端 `wiliwili`（主动刷 B 站首页与 4K 弹幕场景；手机无线投屏归属 `cast` skill）**：
  - `name` 固定设为 `wiliwili`（对应 `windowClass` 为 `groot-gamescope-wiliwili`）。
  - `command` 设为 `/usr/bin/bwrap`，`args` 依次传入 `--tmpfs`、`/`、`--dev-bind`、`/dev`、`/dev`、`--proc`、`/proc`、`--ro-bind`、`/sys`、`/sys`、`--ro-bind`、`/usr`、`/usr`、`--symlink`、`usr/lib`、`/lib`、`--symlink`、`usr/lib64`、`/lib64`、`--symlink`、`usr/bin`、`/bin`、`--ro-bind`、`/etc`、`/etc`、`--bind`、`/run`、`/run`、`--bind`、`/tmp`、`/tmp`、`--bind`、`/var`、`/var`、`--bind`、`/home/yjgbg`、`/home/yjgbg`、`--ro-bind`、`/home/yjgbg/.local/share/wiliwili/app/files`、`/app` 以及 `/app/bin/wiliwili`。
  - `exposeWayland` 保持 `false`；`env` 中将 `LD_LIBRARY_PATH` 设为 `/home/yjgbg/.local/share/wiliwili/syslibs/usr/lib/x86_64-linux-gnu`，并将 `XDG_CONFIG_HOME` 设为 `/home/yjgbg/.config`。

## 错误码与排障建议

- `400`（`invalid_gamescope`）：实例名不合法、`cwd` 目录不存在、分辨率或参数越界。
- `404`（`gamescope_not_found`）：指定 `name` 的实例不存在。
- `409`（`gamescope_conflict`）：同名实例仍在运行且未传 `replace`、对已退出实例发信号，或活动实例数已达 `maxInstances`。
- `502`（`gamescope_start_failed` / `gamescope_signal_failed`）：内部程序启动即崩溃退出（直接检查错误信息附带的日志尾部，或开启 `includeExited` 与 `includeLogs` 查看原因）。
- `503`（`gamescope_unavailable`）：本机缺少 `gamescope` 可执行文件或宿主图形会话未启动。
