;;; twincat-st-member-indent-test.el --- Member contents indented on screen  -*- lexical-binding: t; -*-

;;; Commentary:

;; `twincat-st-member-indent-mode', at the buffer seam: what each line
;; shows as its `line-prefix', and that the text never changes.  Views
;; are written by hand.  Run with `make check'.

;;; Code:

(require 'twincat-st-test-support
         (expand-file-name "twincat-st-test-support.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun twincat-st-member-indent-test-shown ()
  "Return the buffer as shown: each line after its prefix's tab count.
A line reads \"N|TEXT\", N the tabs its `line-prefix' shows."
  (save-excursion
    (goto-char (point-min))
    (let (lines)
      (while (not (eobp))
        (let ((prefix (get-text-property (point) 'line-prefix)))
          (push (format "%d|%s" (length prefix)
                        (buffer-substring-no-properties
                         (point) (line-end-position)))
                lines))
        (forward-line 1))
      (mapconcat #'identity (nreverse lines) "\n"))))

(defmacro twincat-st-member-indent-test-with (text &rest body)
  "Run BODY in a `twincat-st-mode' buffer holding TEXT, the mode on."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (twincat-st-mode)
     (set-buffer-modified-p nil)
     (twincat-st-member-indent-mode 1)
     (goto-char (point-min))
     ,@body))

(defconst twincat-st-member-indent-test-view
  "FUNCTION_BLOCK FB_Lamp
VAR
	lit	: BOOL;
END_VAR

{folder 'Settings'}
{attribute 'monitoring' := 'call'}
PROPERTY PUBLIC Level : INT
GET
VAR
END_VAR
Level := 1;
END_GET
SET
VAR
END_VAR
lit := Level > 0;
END_SET
END_PROPERTY

METHOD Toggle
VAR_INPUT
	on	: BOOL;
END_VAR
IF on THEN
	lit := NOT lit;
END_IF
END_METHOD

lit := FALSE;
END_FUNCTION_BLOCK
"
  "A view with a folder, pragmas, a property with both accessors, a
method and a body.")

(ert-deftest twincat-st-member-indent-test-shows-member-contents-indented ()
  "Member contents show one tab in, accessor contents two; nothing else."
  (twincat-st-member-indent-test-with twincat-st-member-indent-test-view
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Lamp
0|VAR
0|	lit	: BOOL;
0|END_VAR
0|
0|{folder 'Settings'}
0|{attribute 'monitoring' := 'call'}
0|PROPERTY PUBLIC Level : INT
1|GET
2|VAR
2|END_VAR
2|Level := 1;
1|END_GET
1|SET
2|VAR
2|END_VAR
2|lit := Level > 0;
1|END_SET
0|END_PROPERTY
0|
0|METHOD Toggle
1|VAR_INPUT
1|	on	: BOOL;
1|END_VAR
1|IF on THEN
1|	lit := NOT lit;
1|END_IF
0|END_METHOD
0|
0|lit := FALSE;
0|END_FUNCTION_BLOCK"))
    (should (equal (buffer-string) twincat-st-member-indent-test-view))
    (should-not (buffer-modified-p))))

(ert-deftest twincat-st-member-indent-test-comments-and-strings-follow-their-surroundings ()
  "A member line inside a comment or string neither opens nor closes."
  (twincat-st-member-indent-test-with "\
FUNCTION_BLOCK FB_Note
(*
METHOD Old
*)
METHOD Speak
(* nested (* comment *)
END_METHOD
GET
*)
msg := 'two
END_METHOD
lines';
END_METHOD
END_FUNCTION_BLOCK
"
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Note
0|(*
0|METHOD Old
0|*)
0|METHOD Speak
1|(* nested (* comment *)
1|END_METHOD
1|GET
1|*)
1|msg := 'two
1|END_METHOD
1|lines';
0|END_METHOD
0|END_FUNCTION_BLOCK"))))

(defconst twincat-st-member-indent-test-small
  "FUNCTION_BLOCK FB_Small
METHOD One
a := 1;
END_METHOD

METHOD Two
b := 2;
END_METHOD

c := 3;
END_FUNCTION_BLOCK
"
  "A view with two methods and a body.")

(ert-deftest twincat-st-member-indent-test-typing-a-member-indents-it ()
  "A member typed into the view shows indented as soon as it is typed."
  (twincat-st-member-indent-test-with twincat-st-member-indent-test-small
    (search-forward "c := 3;")
    (beginning-of-line)
    (insert "METHOD Three\n")
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Small
0|METHOD One
1|a := 1;
0|END_METHOD
0|
0|METHOD Two
1|b := 2;
0|END_METHOD
0|
0|METHOD Three
1|c := 3;
1|END_FUNCTION_BLOCK"))
    (insert "x := 0;\nEND_METHOD\n\n")
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Small
0|METHOD One
1|a := 1;
0|END_METHOD
0|
0|METHOD Two
1|b := 2;
0|END_METHOD
0|
0|METHOD Three
1|x := 0;
0|END_METHOD
0|
0|c := 3;
0|END_FUNCTION_BLOCK"))))

(ert-deftest twincat-st-member-indent-test-deleting-a-close-reindents-below ()
  "Deleting a member's closing line carries its contents on below it."
  (twincat-st-member-indent-test-with twincat-st-member-indent-test-small
    (search-forward "END_METHOD")
    (delete-region (line-beginning-position) (1+ (line-end-position)))
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Small
0|METHOD One
1|a := 1;
1|
0|METHOD Two
1|b := 2;
0|END_METHOD
0|
0|c := 3;
0|END_FUNCTION_BLOCK"))))

(ert-deftest twincat-st-member-indent-test-deleting-a-member-leaves-the-rest ()
  "Deleting a whole member leaves the others as they showed."
  (twincat-st-member-indent-test-with twincat-st-member-indent-test-small
    (search-forward "METHOD One")
    (let ((start (line-beginning-position)))
      (search-forward "END_METHOD\n\n")
      (delete-region start (point)))
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Small
0|METHOD Two
1|b := 2;
0|END_METHOD
0|
0|c := 3;
0|END_FUNCTION_BLOCK"))))

(ert-deftest twincat-st-member-indent-test-commenting-out-a-close ()
  "Opening a comment over a member's closing line carries the member on."
  (twincat-st-member-indent-test-with twincat-st-member-indent-test-small
    (search-forward "a := 1;")
    (insert " (*")
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Small
0|METHOD One
1|a := 1; (*
1|END_METHOD
1|
1|METHOD Two
1|b := 2;
1|END_METHOD
1|
1|c := 3;
1|END_FUNCTION_BLOCK"))
    (insert "*)")
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Small
0|METHOD One
1|a := 1; (**)
0|END_METHOD
0|
0|METHOD Two
1|b := 2;
0|END_METHOD
0|
0|c := 3;
0|END_FUNCTION_BLOCK"))))

(ert-deftest twincat-st-member-indent-test-nesting-a-comment-deeper ()
  "Nesting a comment deeper carries it, and the member, on further."
  (twincat-st-member-indent-test-with "\
FUNCTION_BLOCK FB_Deep
METHOD One
(* note
more
*)
END_METHOD

x := 1;
END_FUNCTION_BLOCK
"
    (search-forward "note")
    (insert " (*")
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Deep
0|METHOD One
1|(* note (*
1|more
1|*)
1|END_METHOD
1|
1|x := 1;
1|END_FUNCTION_BLOCK"))))

(ert-deftest twincat-st-member-indent-test-turning-off-shows-the-text-as-is ()
  "Turning the mode off removes every prefix and modifies nothing."
  (twincat-st-member-indent-test-with twincat-st-member-indent-test-small
    (twincat-st-member-indent-mode -1)
    (should (equal (twincat-st-member-indent-test-shown) "\
0|FUNCTION_BLOCK FB_Small
0|METHOD One
0|a := 1;
0|END_METHOD
0|
0|METHOD Two
0|b := 2;
0|END_METHOD
0|
0|c := 3;
0|END_FUNCTION_BLOCK"))
    (should-not (buffer-modified-p))
    (insert "METHOD Late\n")
    (should-not (get-text-property (point) 'line-prefix))))

(ert-deftest twincat-st-member-indent-test-copied-text-carries-no-prefix ()
  "Text copied from the view is the text alone, with no prefix."
  (twincat-st-member-indent-test-with twincat-st-member-indent-test-small
    (search-forward "METHOD One")
    (let ((kill-ring nil))
      (copy-region-as-kill (line-beginning-position) (point-max))
      (let ((copied (car kill-ring)))
        (should (string-prefix-p "METHOD One\na := 1;\n" copied))
        (should-not (text-property-not-all 0 (length copied) 'line-prefix nil copied))
        (should-not (text-property-not-all 0 (length copied) 'wrap-prefix nil copied))))))

;;;; A visited object file, the mode on from `twincat-st-mode-hook'

(defmacro twincat-st-member-indent-test-visiting (fixture &rest body)
  "Visit a temporary copy of FIXTURE with the mode on; run BODY there.
In BODY, `file' is the copy's name."
  (declare (indent 1))
  `(twincat-st-test-with-temp-copy file ,fixture
     (let* ((twincat-st-mode-hook (list #'twincat-st-member-indent-mode))
            (make-backup-files nil)
            (buffer (find-file-noselect file)))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer)))))

(defconst twincat-st-member-indent-test-lamp "\
0|FUNCTION_BLOCK FB_Lamp
0|VAR
0|	lit	: BOOL;
0|	brightness	: INT;
0|END_VAR
0|
0|PROPERTY PUBLIC Level : INT
1|GET
2|VAR
2|END_VAR
2|Level := brightness;
1|END_GET
0|END_PROPERTY
0|
0|PROPERTY Switch : BOOL
1|SET
2|VAR
2|END_VAR
2|// TRUE turns the lamp on
2|(*@ body *)
2|lit := Switch;
1|END_SET
0|END_PROPERTY
0|
0|{folder 'Settings'}
0|{attribute 'monitoring' := 'call'}
0|PROPERTY Dim : INT
1|GET
2|VAR
2|END_VAR
2|Dim := 100 - brightness;
1|END_GET
1|SET
2|VAR
2|END_VAR
2|brightness := 100 - Dim;
1|END_SET
0|END_PROPERTY
0|
0|METHOD Toggle
1|lit := NOT lit;
0|END_METHOD
0|
0|IF NOT lit THEN
0|	brightness := 0;
0|END_IF
0|END_FUNCTION_BLOCK"
  "FB_Lamp.TcPOU's view as the mode shows it.")

(defun twincat-st-member-indent-test-lamp-shown (&optional edited)
  "Return `twincat-st-member-indent-test-lamp', EDITED as in its fixture."
  (if edited
      (string-replace "2|Level := brightness;"
                      "2|Level := SEL(lit, 0, brightness);"
                      twincat-st-member-indent-test-lamp)
    twincat-st-member-indent-test-lamp))

(ert-deftest twincat-st-member-indent-test-visiting-shows-it ()
  "Visiting an object file shows its members indented, unmodified."
  (twincat-st-member-indent-test-visiting "FB_Lamp.TcPOU"
    (should (equal (twincat-st-member-indent-test-shown)
                   (twincat-st-member-indent-test-lamp-shown)))
    (should-not (buffer-modified-p))))

(ert-deftest twincat-st-member-indent-test-saving-writes-the-text-alone ()
  "Saving writes what it writes without the mode, then shows it again."
  (twincat-st-member-indent-test-visiting "FB_Lamp.TcPOU"
    (save-buffer)
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes (twincat-st-test-fixture "FB_Lamp.TcPOU"))))
    (search-forward "Level := brightness;")
    (replace-match "Level := SEL(lit, 0, brightness);")
    ;; A marker the save re-renders away: the text changes under the mode.
    (goto-char (point-max))
    (search-backward "lit := NOT lit;")
    (insert "(*@ body *)\n")
    (save-buffer)
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes (twincat-st-test-edited "FB_Lamp.TcPOU"))))
    (should (equal (twincat-st-member-indent-test-shown)
                   (twincat-st-member-indent-test-lamp-shown t)))
    (should-not (buffer-modified-p))))

(ert-deftest twincat-st-member-indent-test-revert-shows-the-new-file ()
  "Reverting to a file changed on disk shows its members indented."
  (twincat-st-member-indent-test-visiting "FB_Lamp.TcPOU"
    (copy-file (twincat-st-test-edited "FB_Lamp.TcPOU") file t)
    (set-file-times file (time-add (current-time) 10))
    (revert-buffer t t)
    (should twincat-st-member-indent-mode)
    (should (equal (twincat-st-member-indent-test-shown)
                   (twincat-st-member-indent-test-lamp-shown t)))))

(ert-deftest twincat-st-member-indent-test-recovery-shows-it ()
  "Recovering an auto-saved view shows its members indented."
  (twincat-st-member-indent-test-visiting "FB_Lamp.TcPOU"
    (search-forward "Level := brightness;")
    (replace-match "Level := SEL(lit, 0, brightness);")
    (auto-save-mode 1)
    (do-auto-save t t)
    (let ((auto-save buffer-auto-save-file-name))
      (unwind-protect
          (progn
            (set-buffer-modified-p nil)
            (revert-buffer t t)
            (set-file-times auto-save (time-add (current-time) 10))
            (cl-letf (((symbol-function 'read-answer) (lambda (&rest _) "yes")))
              (recover-this-file))
            (should twincat-st-member-indent-mode)
            (should (equal (twincat-st-member-indent-test-shown)
                           (twincat-st-member-indent-test-lamp-shown t))))
        (when (file-exists-p auto-save) (delete-file auto-save))))))

(ert-deftest twincat-st-member-indent-test-turned-on-by-hand-survives-revert ()
  "Turned on by hand, the mode stays on through revert and recovery."
  (twincat-st-test-with-temp-copy file "FB_Lamp.TcPOU"
    (let* ((make-backup-files nil)
           (buffer (find-file-noselect file)))
      (unwind-protect
          (with-current-buffer buffer
            (twincat-st-member-indent-mode 1)
            (copy-file (twincat-st-test-edited "FB_Lamp.TcPOU") file t)
            (set-file-times file (time-add (current-time) 10))
            (revert-buffer t t)
            (should twincat-st-member-indent-mode)
            (should (equal (twincat-st-member-indent-test-shown)
                           (twincat-st-member-indent-test-lamp-shown t)))
            (search-forward "END_METHOD")
            (delete-region (line-beginning-position) (1+ (line-end-position)))
            (should (string-suffix-p "\
0|METHOD Toggle
1|lit := NOT lit;
1|
1|IF NOT lit THEN
1|	brightness := 0;
1|END_IF
1|END_FUNCTION_BLOCK" (twincat-st-member-indent-test-shown)))
            (twincat-st-member-indent-mode -1)
            (revert-buffer t t)
            (should-not twincat-st-member-indent-mode)
            (should-not (string-match-p "^[12]|" (twincat-st-member-indent-test-shown))))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest twincat-st-member-indent-test-folding-keeps-it ()
  "Folding a member and showing it again leaves it indented as before."
  (twincat-st-member-indent-test-visiting "FB_Lamp.TcPOU"
    (outline-minor-mode 1)
    (search-forward "METHOD Toggle")
    (outline-hide-subtree)
    (outline-show-all)
    (outline-hide-sublevels 1)
    (outline-show-all)
    (should (equal (twincat-st-member-indent-test-shown)
                   (twincat-st-member-indent-test-lamp-shown)))
    (should-not (buffer-modified-p))))

(provide 'twincat-st-member-indent-test)
;;; twincat-st-member-indent-test.el ends here
