---
name: decide
description: 调用本地System-1决策模型执行多选一路由、结果重排选优或二元判断时使用
---

# 本地 System-1 类型化决策引擎

当需要在不生成长文本的前提下，对一批候选结果（如搜索条目、路由动作、分类标签）通盘横向比选出最佳项并获取归一化概率分布，或对单条文本状态执行带置信度阈值的严格是非（Yes/No）判断，以及查询、拉取和切换本地 GGUF 决策模型时，使用本 skill。B 站一键搜选播直接通过 `bilibili` skill 的 `play` 接口（传 `query`）自动联动本模块。

## 核心模型与多尺寸模型无缝切换

- 统一通过 Groot 服务端的 `decide` 命名空间（`status`、`choice`、`binary`、`pull`）执行，调用前按需检索最新工具签名。
- **非自回归单步概率决策（Non-Generative System-1）**：
  - 服务端一次性将全部候选项编号（`A`–`Z` 及可选的 `0` 全不匹配项）或二元代号（`Y` / `N`）置入同一上下文，关闭思考链并通过 GBNF 语法将输出严格约束在 `1` 个有效代号 Token 上，直接从底层 `top_logprobs` 计算各候选的归一化概率分布。
  - 若对接不支持 `grammar` 扩展字段的标准 OpenAI 兼容服务端，会自动降级为纯标准请求格式重试。
- **`Qwen3-1.7B` 与 `Qwen3-4B` 参数与调用完全一致**：
  - 本机默认由独立的 `llama-server.service`（`127.0.0.1:18082`，启用 Vulkan 加速、目录路由模式 `--models-dir`、`--models-max 1` 与空闲休眠）托管模型目录。
  - `Qwen3-0.6B`、`Qwen3-1.7B`、`Qwen3-4B` 等模型共享完全相同的请求结构与参数：既可在 `$GROOT_HOME/application.conf` 的 `decide.model` 中热切换全局默认模型，也可在单次 `choice`、`binary` 或 `bilibili.play` 调用中通过 `model` 参数临时指定模型（支持直接传简写别名如 `qwen3-1.7b`、`qwen3-4b` 或模型 ID `Qwen3-1.7B-Q8_0`、`Qwen3-4B-Q4_K_M`），底层路由服务会自动按需卸载旧模型并加载目标模型，无需重启任何服务。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `decide` 段）**：
  - `apiBaseUrl`：OpenAI 兼容推理接口前缀，默认 `http://127.0.0.1:18082/v1`。
  - `apiKey`：可选鉴权密钥，本地免鉴权服务留空。
  - `model`：全局默认决策模型标识，默认 `Qwen3-1.7B-Q8_0`（支持填预设别名如 `qwen3-1.7b`、`qwen3-4b` 或带/不带 `.gguf` 后缀的模型名）。
  - `modelsDir` / `modelMirrorUrl`：本地 GGUF 存放目录默认 `~/.local/share/llama-cpp/models`；模型下载源默认 `https://modelscope.cn/models`（也可改为 `https://huggingface.co`）。
  - `timeout` / `topLogprobs` / `useGrammar` / `maxResponseBytes`：单次推理超时默认 `30s`，采样候选对数概率数默认 `20`（范围 `1`–`50`），语法约束默认 `true`，响应上限默认 `1 MiB`（范围 `4 KiB`–`16 MiB`）。
- **多选一横向决策（`choice`）**：
  - `question` 为必填评判准则；可选 `context` 补充待匹配输入或业务背景。
  - `options` 为 `1`–`26` 项候选列表，每项含唯一非空 `id` 与描述文本 `label`（建议将关键鉴别元数据如来源类型、时长、计数一并拼入 `label`）。
  - `allowNone` 默认 `true`（自动加入拒绝项 `0`，当所有候选均不靠谱时返回 `selectedId` 为空并给出 `noneProbability`）；`minConfidence` 默认 `0.0`（范围 `0.0`–`1.0`，最高项概率低于该阈值时同样置空 `selectedId`）；可选 `model` 覆盖单次调用模型。
- **二元是非判断（`binary`）**：
  - 传入必填判定标准 `question` 与待判内容 `context`；`threshold` 默认 `0.5`（范围 `0.0`–`1.0`），当 `yesProbability >= threshold` 时 `answer` 为 `true`；可选 `model` 覆盖单次调用模型。
- **模型拉取（`pull`）与状态检查（`status`）**：
  - `pull` 内置四个预设 `preset`：`qwen3_0_6b`、`qwen3_1_7b`（`Qwen3-1.7B-Q8_0.gguf`）、`qwen3_4b`（`Qwen3-4B-Q4_K_M.gguf`）、`qwen3_4b_q8`（`Qwen3-4B-Q8_0.gguf`），也可不传 `preset` 而指定自定义 `repo` 与 `.gguf` `filename`；已存在同名模型时自动跳过，传 `force` 为 `true` 强制重下。

## 错误码与排障建议

- `400`（`invalid_decide`）：`options` 为空、超过 `26` 项或存在重复 `id`，阈值越界，或 `pull` 参数组合非法。
- `404`（`decide_not_found`）：指定的模型尚未下载到 `modelsDir`，先调用 `pull` 拉取对应预设后再使用。
- `413`（`decide_limit`）：上游响应超出 `maxResponseBytes` 上限。
- `502` / `503` / `504`（`decide_upstream` / `decide_unavailable` / `decide_timeout`）：本地 `llama-server.service` 未运行、端口不可达或首次加载大模型超时，先调用 `status` 核查连通性与本地模型列表。
