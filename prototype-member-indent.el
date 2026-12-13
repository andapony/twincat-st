;;; prototype-member-indent.el --- PROTOTYPE, throw away -*- lexical-binding: t; -*-

;; PROTOTYPE -- not part of the package, not byte-compiled, no tests.
;;
;; Question: does indenting a member's contents *on screen only* feel
;; right in a large function block, and does it hold up while editing?
;;
;; The buffer text is never changed: each line inside a member gets a
;; `line-prefix' (and `wrap-prefix') of one tab, each line inside an
;; accessor two.  Saving, the writer and SMIE indentation are untouched.
;;
;; Try it:
;;   M-: (load-file "~/cetos/twincat-st/prototype-member-indent.el")
;;   visit a large .TcPOU, then  M-x twincat-st-proto-indent-mode
;; The mode line shows " Ind:N", the display depth of point's line.

(require 'twincat-st)

(defconst twincat-st-proto--member-re
  "^\\(?:METHOD\\|PROPERTY\\)\\_>"
  "A member's header line.")

(defconst twincat-st-proto--end-member-re
  "^\\(?:END_METHOD\\|END_PROPERTY\\)[ \t]*$")

(defconst twincat-st-proto--accessor-re "^\\(?:GET\\|SET\\)[ \t]*$")

(defconst twincat-st-proto--end-accessor-re "^\\(?:END_GET\\|END_SET\\)[ \t]*$")

(defvar-local twincat-st-proto--timer nil)

(defun twincat-st-proto--prefix (depth)
  (and (> depth 0) (make-string depth ?\t)))

(defun twincat-st-proto--refresh (&optional buffer)
  "Recompute every line's display depth in BUFFER (or the current one)."
  (with-current-buffer (or buffer (current-buffer))
    (setq twincat-st-proto--timer nil)
    (when twincat-st-proto-indent-mode
      (save-excursion
        (save-restriction
          (widen)
          (with-silent-modifications
            (let ((case-fold-search t)
                  (inside 0))           ; depth of the lines below this one
              (goto-char (point-min))
              (while (not (eobp))
                (let* ((in-text (nth 8 (syntax-ppss)))
                       (depth
                        (cond
                         (in-text inside)
                         ((looking-at twincat-st-proto--member-re)
                          (setq inside 1) 0)
                         ((looking-at twincat-st-proto--end-member-re)
                          (setq inside 0) 0)
                         ((and (> inside 0)
                               (looking-at twincat-st-proto--accessor-re))
                          (setq inside 2) 1)
                         ((and (> inside 0)
                               (looking-at twincat-st-proto--end-accessor-re))
                          (setq inside 1) 1)
                         (t inside)))
                      (prefix (twincat-st-proto--prefix depth))
                      (end (min (point-max) (1+ (line-end-position)))))
                  (put-text-property (point) end 'line-prefix prefix)
                  (put-text-property (point) end 'wrap-prefix prefix)
                  (put-text-property (point) end 'twincat-st-proto-depth depth))
                (forward-line 1)))))))
    (force-mode-line-update)))

(defun twincat-st-proto--schedule (&rest _)
  (unless twincat-st-proto--timer
    (setq twincat-st-proto--timer
          (run-with-idle-timer 0.05 nil #'twincat-st-proto--refresh
                               (current-buffer)))))

(defun twincat-st-proto--lighter ()
  (format " Ind:%s"
          (or (get-text-property (line-beginning-position)
                                 'twincat-st-proto-depth)
              "?")))

(define-minor-mode twincat-st-proto-indent-mode
  "PROTOTYPE: indent member contents on screen, not in the text."
  :lighter (:eval (twincat-st-proto--lighter))
  (if twincat-st-proto-indent-mode
      (progn
        (add-hook 'after-change-functions #'twincat-st-proto--schedule nil t)
        ;; A save re-renders the buffer; make sure the prefixes follow.
        (add-hook 'after-save-hook #'twincat-st-proto--refresh nil t)
        (twincat-st-proto--refresh))
    (remove-hook 'after-change-functions #'twincat-st-proto--schedule t)
    (remove-hook 'after-save-hook #'twincat-st-proto--refresh t)
    (with-silent-modifications
      (remove-list-of-text-properties
       (point-min) (point-max)
       '(line-prefix wrap-prefix twincat-st-proto-depth)))))

(provide 'prototype-member-indent)
;;; prototype-member-indent.el ends here
