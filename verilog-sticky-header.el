;;; verilog-sticky-header.el --- VS Code-style sticky scroll for Verilog -*- lexical-binding: t; coding: utf-8 -*-

;; Copyright (C) 2026 hyljjy

;; Author: hyljjy
;; URL: https://github.com/hyljjy/verilog-sticky-header
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, convenience
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The header line shows the current module.  Below it, the first lines of
;; the enclosing always, case, state label, if and instance that have
;; scrolled off the top stay pinned, like sticky scroll in VS Code.
;;
;; 顶部栏显示模块名，下面像 VS Code 的 sticky scroll 那样，把已经滚出屏幕的
;; always、case、状态、if、例化的第一行固定住。鼠标左键点击固定行，跳到那一行。
;;
;; Usage / 用法：
;;   (load "/path/to/verilog-sticky-header.el")

;;; Code:

(require 'cl-lib)
(require 'seq)

(defvar verilog-sticky-header-delay 0.1
  "滚动或移动停下多少秒后更新顶部显示。")

(defvar verilog-sticky-header-anchor 'top
  "以哪里为准：`top' 是屏幕最上面一行（同 VS Code），`cursor' 是光标所在行。")

(defvar verilog-sticky-header-style 'lines
  "`lines'：顶部栏显示模块名，下面像 VS Code 那样每层固定一行原文；
`single'：只用顶部栏一行。以光标为准时总是一行。")

(defvar verilog-sticky-header-max-lines 5
  "最多固定几行（不含顶部栏的模块名）。")

(defface verilog-sticky-header-line
  '((((background dark)) :background "#3e3d32" :extend t)
    (t :background "#e8e8e8" :extend t))
  "固定行的背景。"
  :group 'faces)

(defconst verilog-sticky-header--ident "[A-Za-z_][A-Za-z0-9_$]*\\|\\\\[^ \t\n]+")

(defconst verilog-sticky-header--stop-words
  '("begin" "end" "else" "generate" "endgenerate" "endcase" "endfunction" "endtask"
    "endmodule" "endspecify" "endtable" "endprimitive" "endinterface" "endpackage"
    "endclass" "endproperty" "endsequence" "endclocking" "join" "join_any" "join_none")
  "向前找语句开头时遇到就停下的关键字。")

(defconst verilog-sticky-header--not-module
  '("module" "macromodule" "interface" "package" "program" "class" "function" "task"
    "always" "always_ff" "always_comb" "always_latch" "initial" "final" "assign" "deassign"
    "force" "release" "if" "else" "case" "casex" "casez" "for" "while" "repeat" "forever"
    "wait" "input" "output" "inout" "wire" "reg" "logic" "integer" "real" "time" "bit" "byte"
    "int" "genvar" "parameter" "localparam" "defparam" "typedef" "enum" "struct" "import"
    "export" "return" "assert" "assume" "cover" "property" "sequence" "specify" "fork"
    "disable" "unique" "priority" "supply0" "supply1" "tri" "wand" "wor" "signed"
    "and" "nand" "or" "nor" "xor" "xnor" "buf" "not" "bufif0" "bufif1" "notif0" "notif1")
  "出现在语句开头时不可能是例化的关键字。")

(defun verilog-sticky-header--skip-space ()
  (forward-comment (buffer-size)))

(defun verilog-sticky-header--read-ident ()
  "读出光标处的标识符并越过它；不是标识符则返回 nil。"
  (when (looking-at verilog-sticky-header--ident)
    (goto-char (match-end 0))
    (match-string-no-properties 0)))

(defun verilog-sticky-header--module (pos)
  "返回包含 POS 的模块：(名字 . 起始位置)。"
  (save-excursion
    (goto-char pos)
    (let ((bol (line-beginning-position)) found done)
      (goto-char (line-end-position))
      (while (and (not done)
                  (re-search-backward "\\_<\\(endmodule\\|\\(?:macro\\)?module\\)\\_>" nil t))
        (let ((beg (point)) (word (match-string-no-properties 1)))
          (cond
           ((nth 8 (syntax-ppss)))      ; 在注释或字符串里
           ((string= word "endmodule")
            ;; 光标就在 endmodule 这一行时仍算在模块内
            (goto-char beg)
            (when (< beg bol) (setq done t)))
           (t
            (goto-char beg)
            (forward-char (length word))
            (verilog-sticky-header--skip-space)
            (when (looking-at "\\(?:automatic\\|static\\)\\_>")
              (goto-char (match-end 0))
              (verilog-sticky-header--skip-space))
            (let ((name (verilog-sticky-header--read-ident)))
              (when name (setq found (cons name beg))))
            (setq done t)))
          (unless done (goto-char beg))))
      found)))

(defun verilog-sticky-header--statement-start (pos)
  "返回包含 POS 的顶层语句开头。"
  (goto-char pos)
  (let ((state (syntax-ppss)) done)
    (cond ((nth 9 state) (goto-char (car (nth 9 state))))   ; 最外层括号
          ((nth 8 state) (goto-char (nth 8 state))))
    (while (not done)
      (forward-comment (- (buffer-size)))
      (let ((ch (char-before)))
        (cond
         ((or (null ch) (eq ch ?\;)) (setq done t))
         ((memq ch '(?\) ?\] ?\}))
          (goto-char (or (ignore-errors (scan-sexps (point) -1)) (point-min))))
         ((string-match-p "[A-Za-z0-9_$`]" (char-to-string ch))
          (let ((end (point)))
            (skip-chars-backward "A-Za-z0-9_$`")
            (when (member (buffer-substring-no-properties (point) end)
                          verilog-sticky-header--stop-words)
              (goto-char end)
              (setq done t))))
         (t (backward-char 1)))))
    (point)))

(defun verilog-sticky-header--instance (pos)
  "返回包含 POS 的例化：(模块名 例化名 起始位置)。"
  (save-excursion
    (let ((limit (progn (goto-char pos) (line-end-position))) beg type name)
      (verilog-sticky-header--statement-start pos)
      (verilog-sticky-header--skip-space)
      ;; 越过 begin/end 后面的标签，以及 `ifdef 之类的整行编译指令
      (when (looking-at (concat ":[ \t]*\\(?:" verilog-sticky-header--ident "\\)"))
        (goto-char (match-end 0))
        (verilog-sticky-header--skip-space))
      (while (looking-at "`\\(?:ifdef\\|ifndef\\|elsif\\|else\\|endif\\|define\\|undef\\|include\\|timescale\\|default_nettype\\)\\_>")
        (forward-line 1)
        (verilog-sticky-header--skip-space))
      (setq beg (point)
            type (verilog-sticky-header--read-ident))
      (when (and type (<= beg limit)
                 (not (member type verilog-sticky-header--not-module)))
        (verilog-sticky-header--skip-space)
        (when (eq (char-after) ?#)
          (forward-char 1)
          (verilog-sticky-header--skip-space)
          (if (eq (char-after) ?\()
              (goto-char (or (ignore-errors (scan-sexps (point) 1)) (point-max)))
            (skip-chars-forward "A-Za-z0-9_$`.'"))
          (verilog-sticky-header--skip-space))
        (setq name (verilog-sticky-header--read-ident))
        (when name
          (verilog-sticky-header--skip-space)
          (when (eq (char-after) ?\[)
            (goto-char (or (ignore-errors (scan-sexps (point) 1)) (point-max)))
            (verilog-sticky-header--skip-space))
          (when (and (eq (char-after) ?\()
                     (<= pos (or (ignore-errors (scan-sexps (point) 1)) (point-max))))
            (list type name beg)))))))

;;; 过程块解析：always / case / 状态标签 / if 的层级
;; 从所在的 always（或 initial/function/task）开头往后逐条语句解析，走过目标位置时
;; 把当前层级抛出来。层级的每一项是 (类型 文字 起始位置)。

(defvar verilog-sticky-header--pos nil "解析的目标位置。")

(defun verilog-sticky-header--next (path)
  "跳过空白、注释和编译指令；下一个记号已越过目标位置时，抛出 PATH。"
  (verilog-sticky-header--skip-space)
  (while (looking-at "`\\(?:ifdef\\|ifndef\\|elsif\\|else\\|endif\\|define\\|undef\\|include\\)\\_>")
    (forward-line 1)
    (verilog-sticky-header--skip-space))
  (verilog-sticky-header--check path)
  (when (or (eobp) (looking-at "endmodule\\_>"))
    (throw 'verilog-sticky-header nil)))

(defun verilog-sticky-header--check (path)
  (when (> (point) verilog-sticky-header--pos)
    (throw 'verilog-sticky-header path)))

(defun verilog-sticky-header--skip-parens ()
  (verilog-sticky-header--skip-space)
  (when (eq (char-after) ?\() (forward-sexp 1)))

(defun verilog-sticky-header--skip-to (char)
  "越过下一个不在括号里的 CHAR。"
  (let (done)
    (while (not done)
      (skip-chars-forward "^()[]{}\"/;:")
      (let ((c (char-after)))
        (cond ((null c) (throw 'verilog-sticky-header nil))
              ((eq c char) (forward-char 1) (setq done t))
              ((memq c '(?\( ?\[ ?\{ ?\")) (forward-sexp 1))
              ((eq c ?/) (unless (forward-comment 1) (forward-char 1)))
              (t (forward-char 1)))))))

(defun verilog-sticky-header--item (type beg)
  "用 BEG 到光标之间的文字生成一个层级项。"
  (let ((text (buffer-substring-no-properties beg (point))))
    (setq text (replace-regexp-in-string "//[^\n]*\\|/\\*\\(?:.\\|\n\\)*?\\*/" " " text))
    (setq text (replace-regexp-in-string "[ \t\n\r\f]+" " " text))
    (list type (replace-regexp-in-string "\\` \\| ?:?\\'" "" text) beg)))

(defun verilog-sticky-header--block (path end)
  "解析一串语句，直到匹配 END 的关键字。"
  (when (looking-at "[ \t]*:[ \t]*[A-Za-z0-9_$]+")   ; begin : 名字
    (goto-char (match-end 0)))
  (verilog-sticky-header--next path)
  (while (not (looking-at end))
    (verilog-sticky-header--statement path)
    (verilog-sticky-header--next path))
  (goto-char (match-end 0))
  (verilog-sticky-header--check path)
  (when (looking-at "[ \t]*:[ \t]*[A-Za-z0-9_$]+")
    (goto-char (match-end 0))))

(defun verilog-sticky-header--statement (path)
  "解析光标处的一条语句。"
  (let ((beg (point)) inner)
    (cond
     ((looking-at "begin\\_>")
      (goto-char (match-end 0))
      (verilog-sticky-header--block path "end\\_>"))
     ((looking-at "fork\\_>")
      (goto-char (match-end 0))
      (verilog-sticky-header--block path "join\\(?:_any\\|_none\\)?\\_>"))
     ((looking-at "\\(?:unique0?\\|priority\\)\\_>")
      (goto-char (match-end 0))
      (verilog-sticky-header--next path)
      (verilog-sticky-header--statement path))
     ((looking-at "if\\_>")
      (goto-char (match-end 0))
      (verilog-sticky-header--branch path beg)
      (while (save-excursion
               (verilog-sticky-header--skip-space)
               (when (looking-at "else\\_>") (setq beg (point))))
        (goto-char beg)
        (verilog-sticky-header--check path)
        (forward-char 4)
        (let ((else-end (point)))
          (verilog-sticky-header--skip-space)
          (if (looking-at "if\\_>")
              (goto-char (match-end 0))
            (goto-char else-end)))
        (verilog-sticky-header--branch path beg)))
     ((looking-at "\\(?:for\\|while\\|repeat\\)\\_>")
      (goto-char (match-end 0))
      (verilog-sticky-header--branch path beg))
     ((looking-at "forever\\_>")
      (goto-char (match-end 0))
      (verilog-sticky-header--next path)
      (verilog-sticky-header--statement path))
     ((looking-at "case[xz]?\\_>")
      (goto-char (match-end 0))
      (verilog-sticky-header--skip-parens)
      (setq inner (append path (list (verilog-sticky-header--item 'case beg))))
      (verilog-sticky-header--check inner)
      (verilog-sticky-header--next inner)
      (while (not (looking-at "endcase\\_>"))
        (setq beg (point))
        (if (looking-at "default[ \t]*[^: \t]")
            (forward-char 7)
          (verilog-sticky-header--skip-to ?:))
        (let ((label (append inner (list (verilog-sticky-header--item 'label beg)))))
          (verilog-sticky-header--check label)
          (verilog-sticky-header--next label)
          (verilog-sticky-header--statement label))
        (verilog-sticky-header--next inner))
      (goto-char (match-end 0))
      (verilog-sticky-header--check inner))
     ((looking-at "[@#]")
      (forward-char 1)
      (verilog-sticky-header--skip-space)
      (if (eq (char-after) ?\() (forward-sexp 1) (skip-chars-forward "A-Za-z0-9_$.*'`"))
      (verilog-sticky-header--next path)
      (verilog-sticky-header--statement path))
     (t (verilog-sticky-header--skip-to ?\;)
        (verilog-sticky-header--check path)))))

(defun verilog-sticky-header--branch (path beg)
  "解析 if / else / for 之后的条件和它管的那条语句。"
  (unless (string-suffix-p "else" (buffer-substring-no-properties beg (point)))
    (verilog-sticky-header--skip-parens))
  (let ((inner (append path (list (verilog-sticky-header--item 'if beg)))))
    (verilog-sticky-header--check inner)
    (verilog-sticky-header--next inner)
    (verilog-sticky-header--statement inner)))

(defun verilog-sticky-header--blocks (pos start)
  "返回包含 POS 的过程块层级，从外到内；START 是所在模块的起点。"
  (save-excursion
    (goto-char pos)
    ;; 光标在行首空白里时，按这一行的第一个字算
    (when (<= pos (save-excursion (back-to-indentation) (point)))
      (back-to-indentation))
    (setq verilog-sticky-header--pos (point))
    (end-of-line)
    (let (beg word)
      (while (and (not beg)
                  (re-search-backward "\\_<\\(always\\(?:_ff\\|_comb\\|_latch\\)?\\|initial\\|final\\|function\\|task\\)\\_>" start t))
        (unless (or (nth 8 (syntax-ppss)) (> (point) verilog-sticky-header--pos))
          (setq beg (point) word (match-string-no-properties 1))))
      (when beg
        (goto-char beg)
        (forward-char (length word))
        (catch 'verilog-sticky-header
          (if (member word '("function" "task"))
              (progn
                (save-excursion (verilog-sticky-header--skip-to ?\;)
                                (forward-char -1)
                                (setq word (concat "end" word))
                                (let ((stop (point)))
                                  (goto-char beg)
                                  (re-search-forward "[;(]" (1+ stop) t)
                                  (forward-char -1)
                                  (setq beg (verilog-sticky-header--item 'always beg))))
                (verilog-sticky-header--skip-to ?\;)
                (verilog-sticky-header--check (list beg))
                (verilog-sticky-header--block (list beg) (concat word "\\_>")))
            (verilog-sticky-header--skip-space)
            (when (eq (char-after) ?@)
              (forward-char 1)
              (verilog-sticky-header--skip-space)
              (if (eq (char-after) ?\() (forward-sexp 1) (skip-chars-forward "*A-Za-z0-9_$")))
            (let ((path (list (verilog-sticky-header--item 'always beg))))
              (verilog-sticky-header--check path)
              (verilog-sticky-header--next path)
              (verilog-sticky-header--statement path)))
          nil)))))

(defun verilog-sticky-header--goto (event)
  "跳到 EVENT 点击的名字所在行。"
  (interactive "e")
  (let* ((posn (event-start event))
         (str (posn-string posn))
         (point (posn-point posn))
         (target (or (and str (get-text-property (cdr str) 'verilog-sticky-header-pos (car str)))
                     ;; 点在固定行上时，位置记在盖住这一行的 overlay 上
                     (and (integer-or-marker-p point)
                          (with-current-buffer (window-buffer (posn-window posn))
                            (get-char-property point 'verilog-sticky-header-pos
                                               (posn-window posn)))))))
    (when target
      (select-window (posn-window posn))
      (push-mark nil t)
      (goto-char target)
      (back-to-indentation))))

(defconst verilog-sticky-header--keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] #'verilog-sticky-header--goto)
    (define-key map [mouse-1] #'verilog-sticky-header--goto)
    (define-key map [down-mouse-1] #'ignore)
    map))

(defvar verilog-sticky-header-max-text 45
  "单个 if 条件等最多显示多少个字符。模块名和状态名不截断。")

(defun verilog-sticky-header--segment (type text pos)
  "生成一段可点击的文字。"
  (let* ((face (cond ((memq type '(module label))
                      '(:inherit font-lock-function-name-face :weight bold))
                     ((eq type 'if) nil)
                     (t 'font-lock-keyword-face)))
         (short (if (memq type '(module label)) text
                  (truncate-string-to-width text verilog-sticky-header-max-text nil nil "..."))))
    (propertize short
                'face face
                'verilog-sticky-header-pos pos
                'mouse-face 'highlight
                'help-echo (format "line %d: %s\nmouse-1: jump" (line-number-at-pos pos) text)
                'keymap verilog-sticky-header--keymap)))

(defvar verilog-sticky-header-show '(module label if)
  "顶部显示哪些层级：module 模块和例化、label 状态名、if 最内层条件，
还可以加上 always 和 case。")

(defun verilog-sticky-header--select (items)
  "从 ITEMS 里挑出要显示的层级；if 只留最内层的一个。"
  (let ((last-if (assq 'if (reverse items))))
    (delq nil (mapcar (lambda (i)
                        (and (memq (car i) verilog-sticky-header-show)
                             (or (not (eq (car i) 'if)) (eq i last-if))
                             i))
                      items))))

(defun verilog-sticky-header--normalize (pos)
  "光标在行首空白、行尾或行末注释里时，换成本行最近的代码位置。"
  (save-excursion
    (goto-char pos)
    (let ((bol (line-beginning-position))
          (indent (progn (back-to-indentation) (point))))
      (if (<= pos indent)
          indent
        (goto-char pos)
        (let ((state (syntax-ppss)))
          (when (nth 4 state) (goto-char (max bol (nth 8 state)))))
        (when (or (< (point) pos) (looking-at "[ \t]*\\(?:$\\|//\\|/\\*\\)"))
          (skip-chars-backward " \t" bol)
          (when (> (point) indent) (backward-char 1)))
        (point)))))

(defun verilog-sticky-header--items (pos)
  "返回 POS 处从外到内的所有层级，第一项是模块；不在模块里则返回 nil。"
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (let* ((case-fold-search nil)
               (parse-sexp-ignore-comments t)
               (pos (verilog-sticky-header--normalize pos))
               (module (verilog-sticky-header--module pos))
               (blocks (and module (ignore-errors (verilog-sticky-header--blocks pos (cdr module)))))
               (inst (and module (not blocks) (verilog-sticky-header--instance pos))))
          (append (and module (list (list 'module (car module) (cdr module))))
                  blocks
                  (and inst (list (list 'module (concat (car inst) " " (nth 1 inst)) (nth 2 inst))))))))))

(defun verilog-sticky-header--text (pos)
  "生成 POS 处应显示在顶部栏的文字。"
  (let ((items (verilog-sticky-header--items pos)))
    (concat " "
            (mapconcat (lambda (i) (apply #'verilog-sticky-header--segment i))
                       (if (verilog-sticky-header--lines-p)
                           (and items (list (car items)))
                         (verilog-sticky-header--select items))
                       (propertize "  >  " 'face 'shadow)))))

;;; 多行显示：每个窗口用若干 overlay 盖住最上面几行，显示各层的原文

(defvar verilog-sticky-header-mode)
(defvar verilog-sticky-header--timer nil)
(defvar-local verilog-sticky-header--cache nil "(修改计数 . 行首位置到层级的哈希表)。")

(defun verilog-sticky-header--lines-p ()
  (and (eq verilog-sticky-header-style 'lines)
       (eq verilog-sticky-header-anchor 'top)))

(defun verilog-sticky-header--items-at (bol)
  "同 `verilog-sticky-header--items'，但没有编辑过就用上次的结果。"
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql tick (car verilog-sticky-header--cache))
      (setq verilog-sticky-header--cache (cons tick (make-hash-table))))
    (let* ((table (cdr verilog-sticky-header--cache))
           (hit (gethash bol table 'none)))
      (if (eq hit 'none)
          (puthash bol (ignore-errors (verilog-sticky-header--items bol)) table)
        hit))))

(defun verilog-sticky-header--bol (pos &optional n)
  "POS 往后第 N 行的行首。"
  (save-excursion (goto-char pos) (forward-line (or n 0)) (point)))

(defun verilog-sticky-header--rows (start max)
  "窗口从 START 开始显示时应固定的各行行首，从外到内，最多 MAX 行。
固定 n 行会盖住 n 行，所以要按没被盖住的第一行来算。"
  (let ((n 0) rows done)
    (while (not done)
      (let* ((line (verilog-sticky-header--bol start n))
             (items (cdr (verilog-sticky-header--items-at line)))
             (kept nil))
        (dolist (item items)
          (let ((bol (verilog-sticky-header--bol (nth 2 item))))
            (when (and (< bol line) (not (assq bol kept)))
              (push (cons bol (car item)) kept))))
        (setq kept (nreverse kept))
        ;; 太多时先去掉外层的 if，保留 always、case、状态和最内层的 if
        (while (> (length kept) max)
          (setq kept (delq (or (rassq 'if kept) (car kept)) kept)))
        (setq kept (mapcar #'car kept)
              done (or (<= (length kept) n) (>= n max)))
        ;; 多盖一行后层级反而变少，说明有一层的开头刚好被盖住：照样固定它
        (setq rows (if (and done (< (length kept) n) (> (length rows) (length kept)))
                       (seq-take rows n)
                     kept)
              n (1+ n))))
    rows))

(defun verilog-sticky-header--row-string (bol win)
  "BOL 那一行的原文，带语法颜色和背景。"
  (let* ((eol (save-excursion (goto-char bol) (line-end-position)))
         (_ (unless (get-text-property bol 'fontified)
              (ignore-errors (font-lock-ensure bol eol))))
         (src (buffer-substring bol eol))
         (str (substring-no-properties src))
         (i 0))
    (while (< i (length src))
      (let ((next (or (next-single-property-change i 'face src) (length src)))
            (face (get-text-property i 'face src)))
        (when face (put-text-property i next 'face face str))
        (setq i next)))
    (when (>= (string-width str) (window-body-width win))
      (setq str (truncate-string-to-width str (- (window-body-width win) 4) nil nil "...")))
    (setq str (concat str "\n"))
    (add-face-text-property 0 (length str) 'verilog-sticky-header-line t str)
    (add-text-properties 0 (length str)
                         (list 'verilog-sticky-header-pos bol
                               'help-echo (format "line %d\nmouse-1: jump" (line-number-at-pos bol))
                               'keymap verilog-sticky-header--keymap)
                         str)
    str))

(defvar verilog-sticky-header--overlays nil "所有用到的 overlay，用来清理已关闭窗口留下的。")

(defun verilog-sticky-header--purge ()
  "删掉已关闭窗口留下的 overlay。"
  (setq verilog-sticky-header--overlays
        (seq-filter (lambda (ov)
                      (cond ((null (overlay-buffer ov)) nil)
                            ((window-live-p (overlay-get ov 'window)) t)
                            (t (delete-overlay ov) nil)))
                    verilog-sticky-header--overlays)))

(defun verilog-sticky-header--clear (win)
  (mapc #'delete-overlay (window-parameter win 'verilog-sticky-header-overlays))
  (set-window-parameter win 'verilog-sticky-header-overlays nil)
  (set-window-parameter win 'verilog-sticky-header-state nil))

(defun verilog-sticky-header--max-rows (win)
  (min verilog-sticky-header-max-lines (/ (window-body-height win) 3)))

(defun verilog-sticky-header--draw (win start)
  "窗口 WIN 从 START 开始显示时，固定好最上面几行。"
  (let* ((all (verilog-sticky-header--rows start (verilog-sticky-header--max-rows win)))
         (point (window-point win))
         ;; 不盖住光标所在的行
         (room (if (< point start) (length all) (count-lines start (verilog-sticky-header--bol point))))
         (rows (seq-take all room))
         (state (list (current-buffer) start rows (buffer-chars-modified-tick) (window-body-width win))))
    (unless (equal state (window-parameter win 'verilog-sticky-header-state))
      (let ((old (window-parameter win 'verilog-sticky-header-overlays)) new (n 0))
        (dolist (bol rows)
          (let ((beg (if (= n 0) start (verilog-sticky-header--bol start n)))
                (end (verilog-sticky-header--bol start (1+ n)))
                (ov (or (pop old) (make-overlay 1 1))))
            (move-overlay ov beg end (current-buffer))
            (overlay-put ov 'window win)
            (overlay-put ov 'priority 1000)
            (overlay-put ov 'keymap verilog-sticky-header--keymap)
            (overlay-put ov 'verilog-sticky-header-pos bol)
            (overlay-put ov 'display (verilog-sticky-header--row-string bol win))
            (push ov new)
            (cl-pushnew ov verilog-sticky-header--overlays :test #'eq)
            (setq n (1+ n))))
        (mapc #'delete-overlay old)
        (set-window-parameter win 'verilog-sticky-header-overlays (nreverse new))
        (set-window-parameter win 'verilog-sticky-header-state state)))))

(defun verilog-sticky-header--scrolled (win start)
  "窗口滚动时立即更新，挂在 `window-scroll-functions' 上。"
  (when (and (verilog-sticky-header--lines-p) (eq (window-buffer win) (current-buffer)))
    (ignore-errors (verilog-sticky-header--draw win start))))

(defun verilog-sticky-header--before-command ()
  "记下命令执行前窗口从哪里开始显示。"
  (set-window-parameter nil 'verilog-sticky-header-last-start (window-start)))

(defun verilog-sticky-header--uncover (&optional idle)
  "光标落到固定行下面时让它露出来。
主动滚屏（C-e、滚轮等）时移动光标；跳转、搜索、zt 等则滚动窗口，光标不动。
IDLE 非空表示不是由命令触发，这时绝不移动光标。"
  (when (and verilog-sticky-header-mode (verilog-sticky-header--lines-p)
             (eq (window-buffer) (current-buffer)))
    (ignore-errors
      (let* ((start (window-start))
             (last (window-parameter nil 'verilog-sticky-header-last-start))
             ;; 只有明确的滚屏命令才移动光标；按名字匹配，因为 Spacemacs 会加前缀
             (scrolled (and (not idle) last (/= last start)
                            (symbolp this-command)
                            (string-match-p "mwheel\\|pixel-scroll\\|scroll-bar\\|scroll.*\\(?:up\\|down\\)"
                                            (symbol-name this-command))))
             (tries 0) again)
        (when (>= (point) start)
          (setq again t)
          (while (and again (< tries 4))
            (setq tries (1+ tries)
                  start (window-start))
            (let ((rows (length (verilog-sticky-header--rows start (verilog-sticky-header--max-rows nil))))
                  (above (count-lines start (line-beginning-position))))
              (setq again (< above rows))
              (when again
                (if scrolled
                    (let ((column (current-column)))
                      (forward-line (- rows above))
                      (move-to-column column))
                  (set-window-start nil (verilog-sticky-header--bol start (- above rows))))))))
        (verilog-sticky-header--draw (selected-window) (window-start))))))

(defun verilog-sticky-header--update ()
  "更新当前 frame 里所有 Verilog 窗口的顶部显示。"
  (verilog-sticky-header--purge)
  (dolist (win (window-list nil 'no-minibuf))
    (with-current-buffer (window-buffer win)
      (if (not (bound-and-true-p verilog-sticky-header-mode))
          (when (window-parameter win 'verilog-sticky-header-overlays)
            (verilog-sticky-header--clear win))
        (if (not (verilog-sticky-header--lines-p))
            (verilog-sticky-header--clear win)
          (when (eq win (selected-window))
            (verilog-sticky-header--uncover t))
          (ignore-errors (verilog-sticky-header--draw win (window-start win))))
        (let ((text (ignore-errors
                      (verilog-sticky-header--text
                       (if (eq verilog-sticky-header-anchor 'cursor)
                           (window-point win)
                         (window-start win))))))
          (unless (equal-including-properties
                   text (window-parameter win 'verilog-sticky-header))
            (set-window-parameter win 'verilog-sticky-header text)
            (force-mode-line-update)))))))

;;;###autoload
(define-minor-mode verilog-sticky-header-mode
  "在窗口顶部固定显示所在的 Verilog 模块和各层代码。"
  :lighter nil
  (if verilog-sticky-header-mode
      (progn
        (setq header-line-format '(:eval (or (window-parameter nil 'verilog-sticky-header) " ")))
        (add-hook 'window-scroll-functions #'verilog-sticky-header--scrolled nil t)
        (add-hook 'pre-command-hook #'verilog-sticky-header--before-command nil t)
        (add-hook 'post-command-hook #'verilog-sticky-header--uncover 90 t)
        (unless verilog-sticky-header--timer
          (setq verilog-sticky-header--timer
                (run-with-idle-timer verilog-sticky-header-delay t
                                     #'verilog-sticky-header--update))))
    (remove-hook 'window-scroll-functions #'verilog-sticky-header--scrolled t)
    (remove-hook 'pre-command-hook #'verilog-sticky-header--before-command t)
    (remove-hook 'post-command-hook #'verilog-sticky-header--uncover t)
    (verilog-sticky-header--purge)
    (dolist (win (get-buffer-window-list nil nil t))
      (verilog-sticky-header--clear win))
    (kill-local-variable 'header-line-format)))

;;;###autoload
(add-hook 'verilog-mode-hook #'verilog-sticky-header-mode)
;;;###autoload
(add-hook 'verilog-ts-mode-hook #'verilog-sticky-header-mode)

;; 加载时已经打开的 Verilog 文件也立即生效
(dolist (buf (buffer-list))
  (with-current-buffer buf
    (when (derived-mode-p 'verilog-mode 'verilog-ts-mode)
      (verilog-sticky-header-mode 1))))

(provide 'verilog-sticky-header)
;;; verilog-sticky-header.el ends here
