# `~/.emacs.d` AI 协作与项目规范 (AGENTS.md)

> 跨项目通用的软件工程与重构准则（原 Part I）已迁至全局 `~/.pi/agent/AGENTS.md` 作为单一真源；本文件只保留 `~/.emacs.d` 专属的架构边界与构建定制。

---

## `~/.emacs.d` 专属定制 (Project Customization)

### 1. 仓库架构与职责边界（最重要）
- **`init.org` 是配置的唯一真源**：
  - `init.el` 由 `init.org` 通过 `make init-build` 自动生成，只修改 `init.org`，不直接手改 `init.el`。
  - `init.org` 只放声明式组装：`(setup ...)` 块、变量配置（`setopt` / `setq`）、按键绑定（`keymap-set`）、hook 挂载。
- **`lisp/` 存放功能实现**：
  - 非平凡函数、自定义 minor-mode、异步工作流与独立特性放入 `lisp/nowis-<feature>.el`，不塞进 `init.org`。
  - 对外交互命令或入口函数标注 `;;;###autoload`，由 Capsule 自动提取，不手改 `lisp/lisp-autoloads.el`。
- **`lib/` 为 Git Submodule 管理的第三方包**：
  - 由 `lisp/capsule.el`、`.gitmodules` 与 `Makefile` 统一管理，除用户明确要求打补丁外，不修改 `lib/` 下代码。

### 2. 标准构建与验证命令
修改 `init.org` 或 `lisp/*.el` 后，在终端运行对应命令完成同步与自检：
- 修改 `lisp/*.el` 实现或 autoload 且修改 `init.org`：`make -C ~/.emacs.d compile-lisp init-build`
- 仅更新 `lisp/lisp-autoloads.el`（不重编）：`make -C ~/.emacs.d autoloads`
- 仅修改 `init.org`：`make -C ~/.emacs.d init-build`
- 修改 `lisp/*.el` 核心模块或构建逻辑时运行回归测试：`make -C ~/.emacs.d test`
- `init-build` 末尾自动运行 `init-check`，它真正加载一次 `init.el`。只 tangle 不加载，看不出运行时才报的错（例如读取尚未加载的包所绑定的变量）。这一步失败就不算改完。

### 3. Emacs 专属工程约束
1. **内置底座与公开契约**：
   - 优先复用 Emacs Built-in（`project.el`、`vc`、`subr-x`、`seq`、`cl-lib`、`thingatpt`、`comint`）及已安装包的原生配置项（如 `git-commit-usage-message`）。
   - 优先使用公开 Hook 与配置变量，不对第三方包私有函数（`--`）做脆弱的 `advice-add`。
2. **终端协同与异步隔离**：
   - Emacs 与外部终端（如 Pi）协同采用 `OSC 7501` 单向透传协议，保持本地与远端 TRAMP 行为同构。
   - 通过流式协议同步状态，不向活动终端粘贴命令并发送回车（如 `paste "/cmd" + RET`）。
   - 异步请求（如 `gptel-request`）显式绑定隔离 `gptel-use-tools`、`gptel-use-context` 与 `:transforms`。
3. **就地按键可发现性（In-situ Keybinding Hints）**：
   - 新增专用模式、临时编辑工作台或低频模态状态时，在进入时给出简短按键提示。
   - 按键提示统一使用 `(substitute-command-keys "... \\[command] ...")`，不硬编码按键字符串（如 `"[C-c C-c]"`）。
   - **与 `breadcrumb-mode` 共存**：关联磁盘文件的 buffer（`buffer-file-name` 非空）由 `breadcrumb-mode` 占用顶部栏，提示走 `message` 或内置 usage 变量。
   - 仅无磁盘文件的纯临时 buffer 可使用 `header-line-format`。
4. **Elisp 编码与零编译警告**：
   - 文件首行启用 `;;; ... -*- lexical-binding: t; -*-`，文件结尾包含 `(provide '...)`。
   - 命名空间：公共接口命名为 `nowis-<module>-<name>`，私有实现命名为 `nowis-<module>--<name>`。
   - Docstring 首行写完整句子，单行宽度 ≤ 80 字符。
   - 统一使用 Emacs 30/31 现代 API（`when-let*`、`and-let*`、`keymap-set`、`keymap-global-set`）。
