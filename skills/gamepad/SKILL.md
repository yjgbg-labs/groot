---
name: gamepad
description: 绑定手柄组合键或充电底座事件到Groot脚本并查看手柄状态时使用
---

# 手柄组合键与底座事件绑定

当用户要求查看当前连接的无线/有线游戏手柄状态、将手柄组合键（短按或长按）或充电底座拿起/放回事件绑定到 GraalJS 自动化脚本（如一键切游戏、暂停快进投屏、唤醒或息屏电视），以及查询、修改或删除已有手柄绑定时，使用本 skill。游戏容器托管归属 `gamescope` skill，窗口导播切屏归属 `sway` skill，电视硬件控制归属 `adb` skill。

## 核心无抢占模型与选键规范

- 统一通过 Groot 服务端的 `gamepad` 命名空间（`status`、`add`、`list`、`get`、`remove`）管理，调用前按需检索最新工具签名，禁止直接手工修改 `kv.jsonl`。
- **只读被动监听，零游戏输入干扰**：服务端严格以只读方式（`O_RDONLY`，绝不调用 `EVIOCGRAB` 独占锁）读取 `/dev/input/event*` 的 24 字节内核输入帧；Linux 内核会同时将手柄输入无损分发给前台游戏与 Groot 服务端，不影响 SDL 手柄识别、摇杆精度与震动反馈。
- **组合键选键与防误触约定**：
  - 由于不做独占拦截，按组合键时前台游戏也会收到对应按键，因此绑定全局快捷操作时应优先以游戏不消费的 **`GUIDE`（西瓜键 / Home 键）作为修饰键**（如 `GUIDE` 加方向键或功能键），或使用 `SELECT` 加 `START`。
  - 状态机内置修饰键防误触仲裁：同一键组支持同时存在一条短按（`holdMs` 为 `0`）、一条长按（`holdMs` 大于 `0`）以及任意包含该键的超集组合键；按住 `GUIDE` 期间一旦触发过 `GUIDE` 加其他键或触发了长按，松开 `GUIDE` 时不会误触发单键短按；无超集且无长按冲突的叶子组合键在按下瞬间立即响应，支持按住 `GUIDE` 连续点按方向键重复快进或调音量。
- **轴向按键自动归一化**：八位堂与 Xbox 等手柄上报的 `ABS_HAT0X` / `ABS_HAT0Y` 十字键轴事件会自动归一化为 `DPAD_LEFT`、`DPAD_RIGHT`、`DPAD_UP`、`DPAD_DOWN`，模拟扳机 `ABS_Z` / `ABS_RZ`（阈值 `64` 按下、`32` 释放）自动归一化为 `LT` 与 `RT`。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `gamepad` 段）与持久化**：
  - `enabled` 默认 `true`；`inputDir` 默认 `/dev/input`，`sysClassInputDir` 默认 `/sys/class/input`，`sysUsbDir` 默认 `/sys/bus/usb/devices`，热插拔巡检间隔 `pollInterval` 默认 `1s`。
  - `defaultCpu` 默认 `5s`，`defaultTimeout` 默认 `30s`，默认防抖冷却 `defaultCooldownMs` 为 `400` 毫秒（范围 `0`–`60000`）。
  - 所有绑定按 `gamepad:def:<name>` 持久化于 `$GROOT_HOME/kv.jsonl`，处理器源码按 `SHA-256` 预编译缓存，重启自动恢复。
- **创建或更新绑定（`add`，幂等覆盖）**：
  - 参数：`name`（`1`–`128` 位字母、数字、点、下划线或连字符）、`enabled`（默认 `true`）、可选 `description`。
  - 请求体触发器（`buttons` 与 `lifecycle` 必须二选一）：
    - `buttons`：`1`–`8` 个按键名称列表（标准键名：`GUIDE`、`SELECT`、`START`、`LB`、`RB`、`LT`、`RT`、`L3`、`R3`、`DPAD_UP`、`DPAD_DOWN`、`DPAD_LEFT`、`DPAD_RIGHT`、`A`、`B`、`X`、`Y`；同时兼容 `HOME`、`BACK`、`L1`/`R1`、`L2`/`R2`、`UP`/`DOWN`/`LEFT`/`RIGHT` 等别名），配合 `holdMs`（默认 `0` 为短按；长按需设为 `100`–`15000` 毫秒）。
    - `lifecycle`：硬件生命周期事件，可选 `connect`（手柄从关机或充电底座拿起上线；服务启动时已在位的手柄不会误触发）、`dock`（八位堂手柄放回充电底座进入 `2dc8:3109` `IDLE` 态）或 `disconnect`（常规断开离线）；使用 `lifecycle` 时 `holdMs` 必须保持 `0`。
  - 请求体执行参数：必填 GraalJS 脚本源码 `code`（上限 `1 MiB`，唯一形参 `event` 包含 `id`、`binding`、`ts`、`trigger`、`buttons`、`lifecycle`、`holdMs`、`deviceName`、`devicePath`、`docked`，脚本内可直接调用 `tools.*`），可选 `cooldownMs`、`cpu`、`timeout` 与 `resource`。

## 错误码与排障建议

- `400`（`invalid_gamepad`）：同时传或同时省略了 `buttons` 与 `lifecycle`、按键名未知、`holdMs` 介于 `1`–`99` 之间，或 `resource` 资源声明未通过校验。
- `404`（`gamepad_not_found`）：指定 `name` 的绑定不存在。
- `409`（`trigger_conflict`）：相同的按键短按/长按组合或生命周期事件已被另一条绑定占用。
- `413`（`gamepad_limit`）：处理器脚本超过 `1 MiB`。
- 按键未触发脚本时，先调用 `status` 确认 `connected` 为 `true`（核查系统用户具备 `/dev/input/event*` 所在的 `plugdev` 或 `input` 组读权限），再通过 `list` 查看 `triggered`、`failed` 与 `lastError`。
