---
name: sa-vm
description: Use packaged tools for workspace files and code. find_files, list_dir, grep_search, grep_search_async, git_status, git_diff, find_references, find_implementations, file_outline, workspace_outline, repo_map, code_graph, relation_graph, symbol_graph, find_definition, run_host, jev_choose, jev_checklist, jev_thinking, jev_redteam, jev_rank, jev_scope, jev_dispatch, jev_consistency, jev_done, jev_diagnose, jev_edge_cases, jev_blast_radius, jev_intent, jev_next, jev_compress, jev_progress, jev_memory.
---

> 工具名按环境映射（必读：调错名会报 unknown tool）：Muse（经 MCP 加载）唯一可用名是 `mcp__sa_vm__sa_vm_run({"action":"list_dir",...})`；mini 等原生环境用 `sa_vm_run(...)`；CodeBuddy（MCP 工具以 deferred 形式注册）先用 `ToolSearch` 查 `mcp__sa-vm__sa_vm_run` 拿到 schema，再用 `DeferExecuteTool` 以相同 JSON 参数执行，工具列表里没有裸 `sa_vm_run` 也不能直接调用 mcp 全名；其他 MCP 客户端以各自会话工具列表中的 mcp 全名为准。参数与作用完全一致。裸名 `sa_vm_run` / 裸 `read_file` / `edit_file` 在 Muse 会话里不存在或另有所指，`{action:...}` 路由调用只能经 mcp 全名。若报 `unknown tool`，用报错里列出的会话工具 id 全名、原 JSON 参数重试一次，不要换题、不要放弃。


<!-- generated-by-codex-ultra:sa-vm -->
# SA VM 工具
单步任务调用封装动作；复杂批量计算才使用受限脚本。
遵守当前策略白名单，不绕过沙箱或访问工作区外路径。参数以工具 schema 为准。
## 可用方法
- `find_files`：按条件查找文件
- `list_dir`：列出目录内容
- `grep_search`：搜索文本或正则
- `grep_search_async`：并发搜索多个关键词
- `git_status`：查看 Git 工作区状态
- `git_diff`：查看 Git 文件差异
- `find_references`：查找符号定义与引用
- `find_implementations`：查找接口实现
- `file_outline`：提取单文件代码大纲
- `workspace_outline`：提取工程代码大纲
- `repo_map`：生成工程符号依赖图
- `code_graph`：分析代码结构与调用关系
- `relation_graph`：分析符号关系图
- `symbol_graph`：分析符号结构图
- `find_definition`：定位符号定义与实现
- `run_host`：运行白名单外部程序
- `jev_choose`：比较选项并推荐方案
- `jev_checklist`：逐项核验交付清单
- `jev_thinking`：选择思路或立即行动
- `jev_redteam`：审查方案风险
- `jev_rank`：排序候选项
- `jev_scope`：评估任务范围
- `jev_dispatch`：判断并行策略
- `jev_consistency`：核对计划约束
- `jev_done`：核验完成与证据
- `jev_diagnose`：评估根因与修复
- `jev_edge_cases`：筛查边界风险
- `jev_blast_radius`：评估改动影响
- `jev_intent`：判断用户意图
- `jev_next`：选择后续任务
- `jev_compress`：生成压缩计划
- `jev_progress`：评估任务进度
- `jev_memory`：判断记忆范围
JEV 仅提供建议，最终决策由模型负责。
