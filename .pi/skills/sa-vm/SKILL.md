---
name: sa-vm
description: Use packaged tools for workspace files and code. apply_patch, edit_file, write_file, delete_file, safe_delete, move_file, copy_file, read_file, read_lines, read_many, read_file_tail, count_lines, file_info, find_files, list_dir, grep_search, grep_search_async, git_status, git_diff, find_references, find_implementations, file_outline, workspace_outline, repo_map, code_graph, relation_graph, symbol_graph, rename_symbol, move_file_with_imports, find_definition, extract_to_file, extract_component, extract_hook, atomic_refactor, split_plan, split_stage, split_refine, split_repair, split_status, add_import, get_diagnostics, workspace_diagnostics, verify_loop, verify_changed, replay_case, record_case, auto_fix_missing_imports, organize_imports, analyze_scope, analyze_coupling, run_project_check, run_bun, clear_tool_history, add_memory, read_memory, delete_memory, edit_memory, save_note, read_notes, delete_note, run_host, jev_choose, jev_checklist, jev_evaluate, jev_thinking, jev_redteam, jev_rank, jev_scope, jev_dispatch, jev_consistency, jev_done, jev_diagnose, jev_edge_cases, jev_blast_radius, jev_intent, jev_next, jev_compress, jev_progress, jev_memory.
---

> 工具名按环境映射（必读：调错名会报 unknown tool）：Muse（经 MCP 加载）唯一可用名是 `mcp__sa_vm__sa_vm_run({"action":"list_dir",...})`；mini 等原生环境用 `sa_vm_run(...)`；CodeBuddy（MCP 工具以 deferred 形式注册）先用 `ToolSearch` 查 `mcp__sa-vm__sa_vm_run` 拿到 schema，再用 `DeferExecuteTool` 以相同 JSON 参数执行，工具列表里没有裸 `sa_vm_run` 也不能直接调用 mcp 全名；其他 MCP 客户端以各自会话工具列表中的 mcp 全名为准。参数与作用完全一致。裸名 `sa_vm_run` / 裸 `read_file` / `edit_file` 在 Muse 会话里不存在或另有所指，`{action:...}` 路由调用只能经 mcp 全名。若报 `unknown tool`，用报错里列出的会话工具 id 全名、原 JSON 参数重试一次，不要换题、不要放弃。


<!-- generated-by-codex-ultra:sa-vm -->
# SA VM 工具
单步任务调用封装动作；复杂批量计算才使用受限脚本。
遵守当前策略白名单，不绕过沙箱或访问工作区外路径。参数以工具 schema 为准。
只允许必要的受限 TS/Python 脚本；不得启动未授权进程、网络或安装依赖。
## 可用方法
- `apply_patch`：批量应用文件补丁
- `edit_file`：精确替换文件内容
- `write_file`：创建或覆写文件
- `delete_file`：安全删除文件
- `safe_delete`：检查引用后安全删除
- `move_file`：移动或重命名文件
- `copy_file`：复制文件
- `read_file`：读取文件内容
- `read_lines`：按行范围读取
- `read_many`：批量读取多个文件
- `read_file_tail`：读取文件末尾内容
- `count_lines`：统计文件行数
- `file_info`：查询文件状态信息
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
- `rename_symbol`：语义级重命名符号
- `move_file_with_imports`：移动文件并更新导入
- `find_definition`：定位符号定义与实现
- `extract_to_file`：提取代码到新文件
- `extract_component`：提取代码为组件
- `extract_hook`：提取代码为 Hook
- `atomic_refactor`：原子执行代码重构
- `split_plan`：规划大型文件拆分
- `split_stage`：暂存拆分变更
- `split_refine`：细化拆分方案
- `split_repair`：修复拆分草稿
- `split_status`：查看拆分状态
- `add_import`：添加并合并导入语句
- `get_diagnostics`：诊断单文件语法错误
- `workspace_diagnostics`：汇总工作区语法错误
- `verify_loop`：验证代码变更
- `verify_changed`：验证修改文件
- `replay_case`：重放回归案例
- `record_case`：记录回归案例
- `auto_fix_missing_imports`：修复缺失导入
- `organize_imports`：整理导入语句
- `analyze_scope`：分析代码块依赖
- `analyze_coupling`：分析模块耦合
- `run_project_check`：运行预设工程检查
- `run_bun`：运行受限 Bun 命令
- `clear_tool_history`：精简旧工具输出
- `add_memory`：记录工程记忆
- `read_memory`：读取工程记忆
- `delete_memory`：删除工程记忆
- `edit_memory`：更新工程记忆
- `save_note`：保存工程备忘
- `read_notes`：读取工程备忘
- `delete_note`：删除工程备忘
- `run_host`：运行白名单外部程序
- `jev_choose`：比较选项并推荐方案
- `jev_checklist`：逐项核验交付清单
- `jev_evaluate`：按标准评估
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
