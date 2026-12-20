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

;;; evil-block-ghost-test.el ends here
