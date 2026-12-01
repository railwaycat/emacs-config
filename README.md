# My Emacs configuration
这是我的个人配置，可能会存在一些过于个人化的部分。

总的来说我的使用习惯倾向于「减小心智负担」而不是「快速」，所以有些地方我会更多使用M-x和一个好记的交互函数而不是定义太多的按键绑定。

我的主要使用平台是macOS上的mac port和ns port，以及终端下的`emacs -nw`。配置文件会尽可能兼容其他平台，但不常使用的平台可能更新并不及时。

这个配置会兼容Emacs版本最低29最高master HEAD。

# 配置结构
入口是 `init.el`，按列表 `require` 位于 `conf/` 下的各个模块。模块按文件名归类，大部分可以自由选择要不要加载，按键和自定义命令写在各文件开头的 Commentary 里。`M-x dotemacs` 打开配置目录。

下面几组是互斥的，在 `init.el` 里手动切换，两边尽量保持相同的接口和按键：

| 功能 | 主 | 备选 | 共用的接口和按键 |
|---|---|---|---|
| 包管理 | init-elpa | init-straight | `ensure-package`、`upgrade-all-packages` |
| minibuffer 补全 | init-consult | init-helm | `C-c v` 恢复上次会话，`C-c g` 搜当前目录，`C-c G` / `M-s g` 搜整个项目，`C-c SPC` 找项目文件 |
| buffer 内补全 | init-company | init-corfu | `C-;` 手动触发 |
| diagnostics | init-flymake | init-flycheck | `M-n` / `M-p` |
| 输入法 | init-rime | init-pyim | `M-j` |

init-gui/init-terminal 和 init-macos/init-x11 也互斥，由 `init.el` 自动判断。

本机私有的配置放在 `local/init-local.el`，不进 repo，文件不存在也不会报错。模板见 `sample.init-local.el`。

# 安装和升级
包目录按 Emacs 版本分开存放（elpa 是 `elpa-30.2/`，straight 是 `build-30.2`），多个版本共用这份配置时互不干扰。

macOS 不再自带 texinfo，而 Homebrew 装的 texinfo 是 keg-only，不在 PATH 里，这会导致 straight 构建 info 文件失败。所以 straight 配置下用这个命令来 bootstrap 和升级：

```
PATH="$(brew --prefix)/opt/texinfo/bin:$PATH" emacs --batch -l ~/.emacs.d/init.el --eval '(straight-pull-all)'
```

# 模块速览
## 基础
- **init-env**：在 GUI 下用 exec-path-from-shell 同步 shell 的环境变量。
- **init-common**：备份、自动保存和 lock 文件放到 `xdg-state-home` 下；macOS 下删除的文件进回收站；ibuffer 按 repo 分组；orderless 放在这里，供 consult 和 corfu 共用。
- **init-editor**：fill-column 70，用空格缩进；whole-line-or-region（没有选区时 `C-w`/`M-w` 等作用于当前行）；electric-pair 补全 `「」`、`『』`；大文件用 so-long 和 vlf；dogears 记录光标位置；tab-bar 默认隐藏，用名字切换。
- **init-my**：不依赖外部包的小命令，如按 tab-width 平移选区、写作用分屏。

## 补全与搜索
- **init-consult**：vertico + consult + embark + marginalia + consult-dir，绑定大多照 consult README 的推荐。搜索命令以光标处的 symbol 作为初始输入。
- **init-helm**：helm 全家桶。helm 本身没有"搜索整个项目"，借助内置 project.el 实现。
- **init-company** / **init-corfu**：补全候选会滤掉含中文、长数字和过长的词，corfu 下这条规则作用于 cape-dabbrev。corfu 只用 prescient 排序，过滤交给 orderless。

## 代码
- **init-symbols**：默认用内置 etags + xref 保持轻量；citre（ctags/gtags）全局手动开关，eglot 按项目手动开关。Tree-sitter 可用时 remap major mode，语法仓库的版本按 Emacs 版本和 ABI 选择。
- **init-flymake** / **init-flycheck**：flycheck 下 eglot 仍负责 LSP，flycheck 只负责 diagnostics。
- **init-modes**：markdown、dockerfile、yaml、go、beancount 等。CJK 折行用 `word-wrap-by-category` 和 kinsoku，句末识别支持中文标点。
- **init-utils**：project.el、bm、rg、dashboard、magit、vundo、ox-hugo 等。

## 写作
- **init-org**：TODO 关键字是 TODO/NEXT/DONE 和 DEFER/HOLD/ABORT，`NEXT` 表示正在推进。capture、refile 和归档都基于 `org-directory`，agenda 文件列表由该目录下的 `.agenda-files` 维护。强调标记前后可以直接接中文。
- **init-notes**：笔记搜索和日记，目录与 `org-directory` 用同一套规则。
- **init-rime** / **init-pyim**：默认中文，中英之间以空格为界自动切换：汉字+空格后、字母后走英文，英文+空格后回到中文；代码区、minibuffer 默认英文。
- **init-yasnippet**：yasnippet 和 yasnippet-snippets。

## 平台和外观
- **init-gui** / **init-terminal**：GUI 下关掉 tool-bar 和 scroll-bar 并启动 server；终端下打开鼠标支持。
- **init-macos**：option 作为 meta，command 作为 hyper，并绑定一套接近 macOS 习惯的快捷键。CJK 字体按 profile 成套设置。mac port 下启用连字，并在按下 prefix key 后自动把输入法切回 ascii。
- **init-x11**：设置默认字体，Alt 作为 meta。
- **init-theme**：`themes/` 下收了几个主题和一份改过的 solarized，实际启用哪个由 customize 管理。
