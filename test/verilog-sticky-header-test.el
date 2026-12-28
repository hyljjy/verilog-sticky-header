;;; verilog-sticky-header-test.el --- Tests -*- lexical-binding: t; coding: utf-8 -*-

;; emacs -Q --batch -L . -l test/verilog-sticky-header-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'verilog-mode)
(require 'verilog-sticky-header)

(defconst vsh-test-file
  (expand-file-name "fsm_demo.v" (file-name-directory (or load-file-name buffer-file-name))))

(defmacro vsh-test-with-demo (&rest body)
  `(with-temp-buffer
     (insert-file-contents vsh-test-file)
     (verilog-mode)
     ,@body))

(defun vsh-test-line (text)
  "TEXT 第一次出现的行号。"
  (goto-char (point-min))
  (search-forward text)
  (line-number-at-pos))

(defun vsh-test-items (text)
  "TEXT 所在行的层级文字，从外到内。"
  (goto-char (point-min))
  (search-forward text)
  (mapcar #'cadr (verilog-sticky-header--items (match-beginning 0))))

(defun vsh-test-rows (line)
  "窗口从 LINE 行开始显示时固定的各行，去掉首尾空白。"
  (mapcar (lambda (bol)
            (goto-char bol)
            (string-trim (buffer-substring-no-properties bol (line-end-position))))
          (verilog-sticky-header--rows (verilog-sticky-header--bol 1 (1- line)) 5)))

(ert-deftest vsh-module-name-on-next-line ()
  (vsh-test-with-demo
   (should (equal (vsh-test-items "reg [3:0] count") '("fsm_demo")))))

(ert-deftest vsh-outside-module ()
  (vsh-test-with-demo
   (should-not (verilog-sticky-header--items 1))))

(ert-deftest vsh-state-machine ()
  (vsh-test-with-demo
   (should (equal (vsh-test-items "else if (count")
                  '("fsm_demo" "always @(*)" "case (state)" "RUN"
                    "else if (pause)" "else if (count == 4'd15)")))))

(ert-deftest vsh-instance ()
  (vsh-test-with-demo
   (should (equal (vsh-test-items ".clear") '("fsm_demo" "counter u_counter")))))

(ert-deftest vsh-pinned-rows ()
  (vsh-test-with-demo
   (let ((line (vsh-test-line "if (fifo_full)"))
         (outer '("always @(*) begin" "case (state)" "RUN:")))
     ;; 外层的 else if 是没被盖住的第一行，本来就看得见
     (should (equal (vsh-test-rows (- line 4)) outer))
     ;; 再往下滚一行，两层 if 的开头都被盖住，都要固定
     (should (equal (vsh-test-rows (- line 3))
                    (append outer '("else if (pause) begin" "if (fifo_full)")))))))

(ert-deftest vsh-no-rows-at-top ()
  (vsh-test-with-demo
   (should-not (vsh-test-rows 1))))

(ert-deftest vsh-every-level-visible-or-pinned ()
  "没被盖住的第一行，它所属的每一层要么已固定，要么本来就在屏幕上。"
  (vsh-test-with-demo
   (dotimes (i (- (line-number-at-pos (point-max)) 8))
     (let* ((start (verilog-sticky-header--bol 1 i))
            (rows (verilog-sticky-header--rows start 5))
            (first (verilog-sticky-header--bol start (length rows))))
       (when (< (length rows) 5)
         (dolist (item (cdr (verilog-sticky-header--items-at first)))
           (let ((bol (verilog-sticky-header--bol (nth 2 item))))
             (should (or (memq bol rows) (>= bol first))))))))))

;;; verilog-sticky-header-test.el ends here
