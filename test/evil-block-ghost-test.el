;;; evil-block-ghost-test.el --- Tests of evil-block-ghost -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'evil-block-ghost)

(defmacro evil-block-ghost-test--with (text &rest body)
  "Run BODY in a buffer of TEXT in Evil's Normal state, with I bound to `evil-block-ghost-insert'."
  (declare (indent 1))
  `(let ((buffer (generate-new-buffer "evil-block-ghost-test")))
     (unwind-protect
         (with-current-buffer buffer
           (switch-to-buffer buffer)
           (buffer-enable-undo)
           (insert ,text)
           (goto-char (point-min))
           (undo-boundary)
           (evil-local-mode 1)
           (evil-normal-state)
           (evil-local-set-key 'visual "I" #'evil-block-ghost-insert)
           ,@body)
       (kill-buffer buffer))))

(defun evil-block-ghost-test--lines ()
  (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n"))

(ert-deftest evil-block-ghost-test-inserts-on-every-line ()
  (evil-block-ghost-test--with "aaa\nbbb\nccc\n"
    (execute-kbd-macro (kbd "l C-v j j I X Y <escape>"))
    (should (equal (evil-block-ghost-test--lines) '("aXYaa" "bXYbb" "cXYcc" "")))))

(ert-deftest evil-block-ghost-test-one-undo ()
  (evil-block-ghost-test--with "aaa\nbbb\nccc\n"
    (execute-kbd-macro (kbd "l C-v j j I X Y <escape>"))
    (evil-undo 1)
    (should (equal (evil-block-ghost-test--lines) '("aaa" "bbb" "ccc" "")))))

(ert-deftest evil-block-ghost-test-previews-while-typing ()
  "Before Insert state ends, the other lines show what is typed, as overlays rather than text."
  (evil-block-ghost-test--with "aaa\nbbb\nccc\n"
    (execute-kbd-macro (kbd "l C-v j j I X Y"))
    (should (equal (evil-block-ghost-test--lines) '("aXYaa" "bbb" "ccc" "")))
    (should (equal (seq-filter #'identity
                               (mapcar (lambda (ov) (overlay-get ov 'before-string))
                                       (overlays-in (point-min) (point-max))))
                   '("XY" "XY")))
    (execute-kbd-macro (kbd "<escape>"))))

(ert-deftest evil-block-ghost-test-elsewhere-inserts ()
  "Outside a Visual Block, it inserts as `evil-insert' does."
  (evil-block-ghost-test--with "aaa\n"
    (call-interactively #'evil-block-ghost-insert)
    (should (evil-insert-state-p))
    (evil-normal-state)))

(ert-deftest evil-block-ghost-test-skips-short-lines ()
  "As in Vim, a line too short to reach the block's column takes nothing at the column, nor a preview of it."
  (evil-block-ghost-test--with "aaaa\nb\ncccc\n"
    (execute-kbd-macro (kbd "l l C-v j j I X"))
    (should (= (length (seq-filter (lambda (ov) (overlay-get ov 'before-string))
                                   (overlays-in (point-min) (point-max))))
               1))
    (execute-kbd-macro (kbd "<escape>"))
    (should (equal (evil-block-ghost-test--lines) '("aaXaa" "b" "ccXcc" "")))))

(ert-deftest evil-block-ghost-test-short-line-takes-line-end ()
  "A line too short to reach the block's column still takes the text typed at the line end, and shows it."
  (evil-block-ghost-test--with "aaaa\nb\ncccc\n"
    (execute-kbd-macro (kbd "l l C-v j j I X"))
    (end-of-line)
    (execute-kbd-macro (kbd "Z"))
    (should (equal (sort (seq-keep (lambda (ov) (overlay-get ov 'after-string)) (overlays-in (point-min) (point-max)))
                         #'string<)
                   '("Z" "Z")))
    (execute-kbd-macro (kbd "<escape>"))
    (should (equal (evil-block-ghost-test--lines) '("aaXaaZ" "bZ" "ccXccZ" "")))))

(ert-deftest evil-block-ghost-test-line-breaks ()
  "Text that breaks lines, at the column or at the line end, goes to every line."
  (evil-block-ghost-test--with "A\nB\nC\nD\n"
    (execute-kbd-macro (kbd "C-v j j j I * SPC"))
    (end-of-line)
    (execute-kbd-macro (kbd "RET x x RET <escape>"))
    (should (equal (evil-block-ghost-test--lines)
                   '("* A" "xx" "" "* B" "xx" "" "* C" "xx" "" "* D" "xx" "" "")))))

(ert-deftest evil-block-ghost-test-delete-to-line-end ()
  "Text typed after deleting up to the line end goes to the column of the other lines once."
  (evil-block-ghost-test--with "aaa\nbbb\nccc\n"
    (execute-kbd-macro (kbd "l C-v j j I <delete> <delete> X <escape>"))
    (should (equal (evil-block-ghost-test--lines) '("aX" "bXbb" "cXcc" "")))))

(ert-deftest evil-block-ghost-test-backspace-past-column ()
  "As in Vim, an insertion that starts left of the column goes into the first line alone, without a preview."
  (evil-block-ghost-test--with "aaa\nbbb\nccc\n"
    (execute-kbd-macro (kbd "l C-v j j I <backspace> X"))
    (should-not (seq-some (lambda (ov) (overlay-get ov 'before-string)) (overlays-in (point-min) (point-max))))
    (execute-kbd-macro (kbd "<escape>"))
    (should (equal (evil-block-ghost-test--lines) '("Xaa" "bbb" "ccc" "")))))

;;; evil-block-ghost-test.el ends here
