# codediff.el

在真实 Emacs buffer 中进行 VS Code 风格的代码对比、编辑、三方合并与行级评论。底层采用纯 Rust 移植的 VS Code `DefaultLinesDiffComputer`（`advanced`）算法，界面使用窗口限定 overlay，保留原有 major mode、LSP、xref、搜索与撤销历史；也可挂接到 Ediff，无缝兼容 Magit 与 Smerge。

## 构建与安装

需要支持动态模块的 **GNU Emacs 29.1+** 与 **Rust / Cargo**（仅构建时需要，运行时无外部依赖）：

```sh
cd ~/code/codediff
make        # 编译 .elc 与 Rust release 动态模块
make demo   # 启动独立示例（不读取个人配置）
```

使用 `straight.el` 直接从 GitHub 安装：

```elisp
(use-package codediff
  :straight `(codediff :type git :host github :repo "roife/codediff"
                       :files ("codediff*.el"
                               ,(concat "native/target/release/"
                                        (unless (eq system-type 'windows-nt) "lib")
                                        "codediff_native" module-file-suffix))
                       :pre-build ("cargo" "build" "--manifest-path" "native/Cargo.toml"
                                   "--release" "--locked"))
  :custom
  (codediff-command-prefix "C-c v")  ; 可改为任意前缀，nil 表示禁用
  :config
  (repeat-mode 1)                    ; 可选：按一次前缀即可连续操作
  (codediff-ediff-mode 1))           ; 可选：接管 Ediff / Magit 视图
```

或使用本地源码目录（`:load-path "~/code/codediff"`，先运行 `make`）。更新并重新构建后，若已有 Emacs 进程加载过旧版，请重启 Emacs。

## 入口命令

| 命令 | 说明 |
| --- | --- |
| `M-x codediff-files` / `codediff-buffers` | 比较两个文件或 buffer（含未保存修改）；加 `C-u` 直接打开单栏 |
| `M-x codediff-current-file` | 比较磁盘已保存副本与当前 buffer 的未保存修改 |
| `M-x codediff-files3` / `codediff-buffers3` | 三栏比较 A、B、C，以 B 为对齐基准 |
| `M-x codediff-merge-files` / `codediff-merge-buffers` | 三方合并（ours、base、theirs → 独立 result）；加 `C-u` 省略祖先 |
| `M-x codediff-merge-cancel` | 取消仍在后台计算的合并 |
| `M-x codediff-ediff-mode` | 开关 Ediff 兼容模式（保留 Magit / Smerge 控制器与回写流程） |

## 视图与状态栏

- **不占用 `header-line`**：所有状态显示在比较窗口的 `mode-line-process` 中，格式如 `[Mod 2/4 ◆1]`、`[Result 1/3 !2]`、`[Inline -/4 Fold]`，同一 buffer 在普通窗口中不显示。
  - `2/4` 表示当前光标在第 2 处差异块（共 4 处）；`-/4` 表示在未改动区；`0/0` 表示无差异；`!N`/`✓` 表示合并未解决冲突；`◆N` 表示未解决评论数。
- **直接滚动**：双栏/三栏支持鼠标滚轮、触控板像素滚动及 `C-n`/`C-p` 首帧同步，短栏可顺滑滚过虚拟空白。
- **单栏编辑**：直接编辑右侧原文，红色删除块以虚拟 overlay 显示在上方，不会写进文件。

## 按键操作

以下命令仅在比较窗口内生效，默认前缀为 `C-c v`（可通过 `setopt codediff-command-prefix` 即时更换）。开启 `(repeat-mode 1)` 后，带 `✓` 的键只需按一次前缀即可连续按（例如 `C-c v n n > n`、`C-c v m n o n t`）。

| 前缀后按键 | 功能 | `repeat` |
| --- | --- | :---: |
| `n` / `p` | 跳到下一处 / 上一处差异 | ✓ |
| `>` / `<` | 向右 / 向左复制当前差异块（单栏 `>` 用原文恢复当前块） | ✓ |
| `y` / `u` | 复制左侧原文到 kill ring / 撤销最近一次块复制 | ✓ |
| `l` / `x` | 切换布局（双栏 ↔ 单栏 / 三栏）/ 三文档中切换 A/B 与 B/C | ✓ |
| `f` / `j` | 折叠或展开未改动区域 / 跳到移动块另一端 | ✓ |
| `g` / `h` / `q` | 重算差异并重载评论 / 查看快捷键 / 退出比较 | `g` |
| `c` / `r` | 对选区或当前行评论 / 回复当前评论（编辑区 `C-c C-c` 提交、`C-c C-k` 取消） | — |
| `X` / `D` | 解决或重开当前评论线程 / 删除当前评论线程 | `X` |
| `o` / `C-u o` | 折叠或展开当前评论线程 / 全部评论线程 | ✓ |
| `N` / `P` | 跳到下一条 / 上一条评论线程 | ✓ |
| `J` / `C-u J` | 打开当前评论 JSON 文件 / 手动指定或切换 JSON 文件 | — |
| `m n` / `m p` | 合并模式：跳到下一处 / 上一处未解决冲突 | ✓ |
| `m o` / `m t` / `m b` / `m a` | 合并模式：接受 ours / theirs / 两者 / 祖先（支持正常 undo/redo） | ✓ |
| `m r` / `m s` | 合并模式：确认手工解决 / 校验后另存结果（不覆盖输入文件） | `m r` |

## 评论与 JSON 持久化

评论直接以顶层 JSON 数组持久化（无 `format`/`root`/`base`/`head`/`at` 等多余元数据，也可兼容读取 `{"comments": [...]}` 格式）：

```json
[
  {
    "id": "5b9f51",
    "path": "src/a.rs",
    "lines": [33, 33],
    "blob": "<git blob sha1，仅 Git 仓库内写入>",
    "author": "roife",
    "body": "test"
  }
]
```

- **存储位置**：Git 仓库默认存放在共享 `<git-common-dir>/review/<branch>.json`（不污染工作树、跨 worktree 共享）；非 Git 目录默认存放在 `.codediff-review.json`；也可通过 `codediff-comment-file` 自定义路径或函数。首次添加评论或按 `J` 时才会创建文件。
- **按需字段**：`replies` 仅在有回复时写入，`resolved` 仅在已解决时写入 `true`，`blob` 仅在 Git 仓库内写入（用于行号漂移追踪与 `[outdated]` 判定）。
- **人机（Agent）并发协作**：写盘采用“写前检查 mtime 并合并外部改动 + 临时文件原子替换”，保留所有未知字段，后台每秒检测外部更新（`g` 可立即重载），外部 Agent 可直接通过 `jq` 读写。

## 常用配置项

| 选项 | 默认值 | 说明 |
| --- | --- | --- |
| `codediff-command-prefix` | `"C-c v"` | 命令前缀（`kbd` 字符串、键序列或 `nil`） |
| `codediff-ignore-trim-whitespace` | `nil` | 忽略行首尾空白变化（仅影响显示，复制仍用原文） |
| `codediff-compute-moves` | `nil` | 开启移动代码块检测 |
| `codediff-extend-to-subwords` | `nil` | 字符高亮扩展到子词边界 |
| `codediff-timeout` | `5000` | 单次计算超时毫秒数（`0` 不限时；超时后禁止块写入） |
| `codediff-context` | `3` | 折叠未改动区时保留的上下文行数 |
| `codediff-comment-file` | `nil` | 评论 JSON 路径或解析函数 |
| `codediff-comment-author` | `nil` | 评论作者名（默认取 Git `user.name` 或系统用户名） |
| `codediff-comment-show-resolved` | `t` | 是否将已解决评论显示为单行摘要 |

外观颜色可通过 `M-x customize-group RET codediff RET` 调整。

## 测试

```sh
make test               # Rust 单元测试 + 字节编译 + ERT
make test-gui           # GUI 坐标对齐检查
make test-scroll        # 首帧滚动同步检查
make test-direct-scroll # 正文与 Ediff 直接滚动检查
make test-short-scroll  # 短栏跨空白精细滚动检查
```

## 许可

插件采用 [GPL-3.0-or-later](COPYING)。移植自 VS Code 的算法代码（[native/src/advanced/LICENSE.txt](native/src/advanced/LICENSE.txt)）保留 MIT 声明，[行权重计算](native/src/advanced/line_weight.rs) 保留 Sun fdlibm 许可声明。
