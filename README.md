# verilog-sticky-header

VS Code-style sticky scroll for Verilog in Emacs.

在 Emacs 里看 Verilog 时，像 VS Code 那样把所在的代码层级固定在窗口顶部。看大状态机时，不用往回翻也知道自己在哪个状态、哪个 `if` 里。

![demo](images/demo.png)

## English

- The header line shows the current module, even when `module` and its name are on different lines.
- Below it, the first lines of the enclosing `always`, `case`, state label, `if` and instance stay pinned once they scroll off the top.
- Levels come from parsing the code, not from indentation.
- Each window is independent, so splits work.
- Click a pinned line to jump to it.
- No third-party packages needed.

```elisp
(load "/path/to/verilog-sticky-header.el")
```

It turns itself on in `verilog-mode` and `verilog-ts-mode`. Tested on Emacs 31 only.

## 功能

- 顶部栏一直显示模块名，`module` 和名字不在同一行也能认出来。
- 下面固定 `always`、`case`、状态名、`if`、例化的第一行原文，只固定已经滚出屏幕的。
- 按语法判断层级，不看缩进。
- 分屏时每个窗口各算各的，窗口矮时自动少固定几行（最多占三分之一高度）。
- 光标不会被固定行盖住。
- 点击固定行，跳到那一行。
- 不依赖第三方包。

## 安装

下载 `verilog-sticky-header.el`，在 Emacs 配置里加一行：

```elisp
(load "/path/to/verilog-sticky-header.el")
```

Spacemacs 可以把文件放到 `~/.emacs.d/private/local/`，再在 `~/.spacemacs` 的 `dotspacemacs/user-config` 里加：

```elisp
(load (expand-file-name "private/local/verilog-sticky-header.el" user-emacs-directory))
```

打开 `.v` 文件自动生效。如果用 `emacs --daemon`，改完要重启 daemon，或者执行一次 `M-x load-file`，只重开窗口不行。

## 设置

| 变量 | 默认值 | 作用 |
|---|---|---|
| `verilog-sticky-header-max-lines` | `5` | 最多固定几行，层级太多时先省掉外层的 `if` |
| `verilog-sticky-header-style` | `'lines` | `'lines` 固定多行原文；`'single` 只用顶部栏一行 |
| `verilog-sticky-header-anchor` | `'top` | `'top` 以屏幕最上面一行为准；`'cursor` 以光标为准，总是一行 |
| `verilog-sticky-header-show` | `'(module label if)` | 一行显示时包含哪些层级，还可以加 `always`、`case` |
| `verilog-sticky-header-delay` | `0.1` | 停下多少秒后刷新顶部栏 |

固定行的背景色用 face `verilog-sticky-header-line` 调整。

## 已知限制

- 只在 Emacs 31（Windows 和 Linux）上测试过。
- 固定行前面不显示行号，鼠标停在上面会提示。
- 主要按 Verilog 测试，SystemVerilog 的 `class`、`interface` 等没有专门支持。

## 测试

```sh
emacs -Q --batch -L . -l test/verilog-sticky-header-test.el -f ert-run-tests-batch-and-exit
```

## License

GPL-3.0-or-later
