;;; twincat-st-buffer-test.el --- The visited-buffer seam  -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT visits a temporary copy of a fixture, edits and saves it, and
;; checks what the buffer shows and what lands on disk.  It runs
;; through the round trip rather than re-testing it.  Run with
;; `make check'.

;;; Code:

(require 'twincat-st-test-support
         (expand-file-name "twincat-st-test-support.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defmacro twincat-st-buffer-test-visiting (fixture &rest body)
  "Visit a temporary copy of FIXTURE, run BODY in its buffer, clean up.
In BODY, `file' is the copy's name.  Backups are made beside it."
  (declare (indent 1))
  `(twincat-st-test-with-temp-copy file ,fixture
     (let* ((make-backup-files t)
            (backup-inhibited nil)
            (backup-enable-predicate #'always)
            (backup-directory-alist nil)
            (version-control 'never)
            (buffer (find-file-noselect file)))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer)))))

(ert-deftest twincat-st-buffer-test-visiting-shows-the-view ()
  "Visiting an object file shows its view, unmodified, in the mode."
  (dolist (fixture twincat-st-test-fixtures)
    (twincat-st-buffer-test-visiting fixture
      (should (eq major-mode 'twincat-st-mode))
      (should (equal (cons fixture (buffer-string))
                     (cons fixture (twincat-st-test-text
                                    (twincat-st-test-sibling fixture ".view")))))
      (should-not (buffer-modified-p)))))

(ert-deftest twincat-st-buffer-test-visiting-leaves-point-at-the-start ()
  "Visiting an object file leaves point at the start of the view."
  (dolist (fixture twincat-st-test-fixtures)
    (twincat-st-buffer-test-visiting fixture
      (should (equal (cons fixture (point)) (cons fixture (point-min)))))))

(ert-deftest twincat-st-buffer-test-saving-an-edit-writes-the-expected-file ()
  "Editing the view and saving writes the expected bytes."
  (dolist (fixture twincat-st-test-fixtures)
    (twincat-st-buffer-test-visiting fixture
      (erase-buffer)
      (insert (twincat-st-test-text (twincat-st-test-sibling fixture ".edited.view")))
      (save-buffer)
      (should-not (buffer-modified-p))
      (should (equal (cons fixture (twincat-st-test-bytes file))
                     (cons fixture (twincat-st-test-bytes
                                    (twincat-st-test-edited fixture))))))))

(ert-deftest twincat-st-buffer-test-saving-twice-merges-with-the-saved-file ()
  "A second save maps the view onto the file as the first save left it."
  (twincat-st-buffer-test-visiting "E_Colour.TcDUT"
    (erase-buffer)
    (insert (twincat-st-test-text (twincat-st-test-sibling "E_Colour.TcDUT" ".view")))
    (goto-char (point-min))
    (insert "// first\n")
    (save-buffer)
    (goto-char (point-min))
    (delete-region (point-min) (line-beginning-position 2))
    (set-buffer-modified-p t)
    (save-buffer)
    ;; The declaration changed back, so it is written as changed text:
    ;; with one final newline, which the original lacked.
    (should (equal (twincat-st-test-bytes file)
                   (string-replace "END_TYPE]]>" "END_TYPE\r\n]]>"
                                   (twincat-st-test-bytes
                                    (twincat-st-test-fixture "E_Colour.TcDUT")))))))

(ert-deftest twincat-st-buffer-test-unchanged-save-writes-identical-file ()
  "Saving a view that was touched but not changed leaves the file identical."
  (twincat-st-buffer-test-visiting "GVL_Limits.TcGVL"
    (set-buffer-modified-p t)
    (save-buffer)
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes (twincat-st-test-fixture "GVL_Limits.TcGVL"))))))

(ert-deftest twincat-st-buffer-test-backup-holds-the-previous-xml ()
  "Saving makes a backup holding the file's XML from before the first save."
  (twincat-st-buffer-test-visiting "ST_Sample.TcDUT"
    (erase-buffer)
    (insert (twincat-st-test-text (twincat-st-test-sibling "ST_Sample.TcDUT" ".edited.view")))
    (save-buffer)
    (goto-char (point-min))
    (insert "// again\n")
    (save-buffer)
    (should (equal (twincat-st-test-bytes (make-backup-file-name file))
                   (twincat-st-test-bytes (twincat-st-test-fixture "ST_Sample.TcDUT"))))))

(ert-deftest twincat-st-buffer-test-saving-a-structural-edit-writes-the-expected-file ()
  "Adding, deleting, moving members in the buffer and saving writes the
expected file; the buffer then shows the edited view, unmodified."
  (dolist (edit twincat-st-test-structural-edits)
    (pcase-let ((`(,view-file ,expected) (twincat-st-test-structural-files edit)))
      (twincat-st-buffer-test-visiting (car edit)
        (erase-buffer)
        (insert (twincat-st-test-text view-file))
        (save-buffer)
        (should-not (buffer-modified-p))
        (should (equal (cons edit (buffer-string))
                       (cons edit (twincat-st-test-text view-file))))
        (should (equal (cons edit (twincat-st-test-mask-guids
                                   (twincat-st-test-bytes file)
                                   (twincat-st-test-bytes
                                    (twincat-st-test-fixture (car edit)))))
                       (cons edit (twincat-st-test-bytes expected))))))))

(ert-deftest twincat-st-buffer-test-refused-save-writes-nothing ()
  "A view that can't be mapped back is refused; the file is untouched."
  (twincat-st-buffer-test-visiting "GVL_Demo.TcGVL"
    (goto-char (point-max))
    (insert "END_METHOD\n")
    (goto-char (point-min))
    (should-error (save-buffer) :type 'user-error)
    (should (looking-at-p "END_METHOD$"))
    (should (buffer-modified-p))
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes (twincat-st-test-fixture "GVL_Demo.TcGVL"))))))

(ert-deftest twincat-st-buffer-test-unbalanced-method-save-writes-nothing ()
  "A method without its `END_METHOD' is refused on save, point on its header."
  (twincat-st-buffer-test-visiting "PRG_Hold.TcPOU"
    (goto-char (point-min))
    (search-forward "(*@ body *)\nEND_METHOD\n")
    (delete-region (- (point) (length "END_METHOD\n")) (point))
    (goto-char (point-max))
    (should-error (save-buffer) :type 'user-error)
    (should (looking-at-p "METHOD Wait$"))
    (should (buffer-modified-p))
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes (twincat-st-test-fixture "PRG_Hold.TcPOU"))))))

(defun twincat-st-buffer-test-line ()
  "Return the text of the line at point."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(ert-deftest twincat-st-buffer-test-save-re-renders-the-view ()
  "After a save the buffer shows what a fresh visit would, point kept.
A needless `(*@ body *)' typed into the view is gone after the save,
and point stays on the line it was on."
  (twincat-st-buffer-test-visiting "FB_Blinker.TcPOU"
    (let ((view (buffer-string)))
      (goto-char (point-min))
      (re-search-forward "^END_VAR\n\\(?:.*\n\\)*?\\(timer(\\)")
      (goto-char (match-beginning 1))
      (insert "(*@ body *)\n")
      (forward-char 3)
      (save-buffer)
      (should (equal (buffer-string) view))
      (should (equal (twincat-st-buffer-test-line)
                     "timer(IN := enable AND NOT timer.Q, PT := T#500MS);"))
      (should (= (current-column) 3))
      (should-not (buffer-modified-p)))))

(ert-deftest twincat-st-buffer-test-save-adding-a-marker-keeps-point-and-undo ()
  "A save that adds `(*@ body *)' keeps point on its line and undo intact."
  (twincat-st-buffer-test-visiting "FB_Blinker.TcPOU"
    (let ((view (buffer-string)))
      (goto-char (point-min))
      (re-search-forward "^END_VAR\n\\(?:.*\n\\)*?\\(timer(\\)")
      (goto-char (match-beginning 1))
      (undo-boundary)
      (insert "// blinks twice a second\n(*@ body *)\n")
      (undo-boundary)
      (save-buffer)
      (should (equal (twincat-st-buffer-test-line)
                     "timer(IN := enable AND NOT timer.Q, PT := T#500MS);"))
      (should (string-search "END_VAR\n// blinks twice a second\n(*@ body *)\ntimer("
                             (buffer-string)))
      (should-not (buffer-modified-p))
      ;; A fresh visit shows the same.
      (should (equal (buffer-string)
                     (twincat-st-view (twincat-st-test-bytes file))))
      (let ((last-command nil))
        (undo))
      (should (equal (buffer-string) view)))))

(defun twincat-st-buffer-test-auto-save ()
  "Auto-save the current buffer now; return its auto-save file's name."
  (auto-save-mode 1)
  (do-auto-save t t)
  buffer-auto-save-file-name)

(ert-deftest twincat-st-buffer-test-auto-save-holds-the-view ()
  "Auto-saving writes the view's text, not XML, before and after a save."
  (twincat-st-buffer-test-visiting "FB_Quote.TcPOU"
    (goto-char (point-min))
    (insert "// half done ° ]]>\n")
    (let ((auto-save (twincat-st-buffer-test-auto-save)))
      (should (equal (twincat-st-test-text auto-save) (buffer-string)))
      (save-buffer)
      (should-not (file-exists-p auto-save))
      (insert "// more ° ]]>\n")
      (should (equal (twincat-st-buffer-test-auto-save) auto-save))
      (should (equal (twincat-st-test-text auto-save) (buffer-string)))
      (delete-file auto-save))))

(ert-deftest twincat-st-buffer-test-recovery-restores-the-view ()
  "`recover-this-file' restores the auto-saved view over the file on disk.
The recovered view is left modified, and saving it maps it onto the
file's bytes as if it had been typed."
  (twincat-st-buffer-test-visiting "ST_Sample.TcDUT"
    (erase-buffer)
    (insert (twincat-st-test-text (twincat-st-test-sibling "ST_Sample.TcDUT" ".edited.view")))
    (let ((edited (buffer-string))
          (auto-save (twincat-st-buffer-test-auto-save)))
      ;; As after a crash: the view unsaved, the auto-save newer.
      (set-buffer-modified-p nil)
      (revert-buffer t t)
      (set-file-times auto-save (time-add (current-time) 10))
      (cl-letf (((symbol-function 'read-answer) (lambda (&rest _) "yes")))
        (recover-this-file))
      (should (eq major-mode 'twincat-st-mode))
      (should (equal (buffer-string) edited))
      (should (buffer-modified-p))
      (save-buffer)
      (should (equal (twincat-st-test-bytes file)
                     (twincat-st-test-bytes (twincat-st-test-edited "ST_Sample.TcDUT"))))
      (when (file-exists-p auto-save) (delete-file auto-save)))))

(defun twincat-st-buffer-test-change-on-disk (file fixture)
  "Overwrite FILE with FIXTURE's bytes, as another program would."
  (let ((coding-system-for-write 'no-conversion))
    (write-region (twincat-st-test-bytes (twincat-st-test-fixture fixture))
                  nil file nil 'quiet))
  ;; Make the change visible to modtime checks within the same second.
  (set-file-times file (time-add (current-time) 10)))

(ert-deftest twincat-st-buffer-test-revert-shows-the-new-view ()
  "Reverting, as `revert-buffer' and `auto-revert-mode' do, re-renders."
  (dolist (preserve-modes '(nil t))
    (twincat-st-buffer-test-visiting "FB_Valve.TcPOU"
      (goto-char (point-min))
      (search-forward "\nIF open THEN")
      (twincat-st-buffer-test-change-on-disk file "FB_Valve.edited.TcPOU")
      (revert-buffer t t preserve-modes)
      (should (eq major-mode 'twincat-st-mode))
      (when preserve-modes
        (should (equal (twincat-st-buffer-test-line) "IF open THEN")))
      (should (equal (buffer-string)
                     (twincat-st-test-text (twincat-st-test-sibling
                                            "FB_Valve.TcPOU" ".edited.view"))))
      (should-not (buffer-modified-p))
      ;; Saving maps the view onto the new file, not the old one.
      (set-buffer-modified-p t)
      (save-buffer)
      (should (equal (twincat-st-test-bytes file)
                     (twincat-st-test-bytes
                      (twincat-st-test-fixture "FB_Valve.edited.TcPOU")))))))

(ert-deftest twincat-st-buffer-test-revert-to-an-unsupported-object ()
  "Reverting to a file of a kind not supported yet shows its XML, read-only."
  (dolist (preserve-modes '(nil t))
    (twincat-st-buffer-test-visiting "FB_Valve.TcPOU"
      (let ((coding-system-for-write 'no-conversion))
        (write-region twincat-st-buffer-test-unsupported-xml nil file nil 'quiet))
      (set-file-times file (time-add (current-time) 10))
      (revert-buffer t t preserve-modes)
      (should (equal (buffer-string) twincat-st-buffer-test-unsupported-xml))
      (should buffer-read-only)
      (should-not (buffer-modified-p)))))

(ert-deftest twincat-st-buffer-test-external-change-asks-before-saving ()
  "Saving over a file changed on disk since the visit asks first."
  (load "userlock" nil t)          ; before its function is replaced
  (twincat-st-buffer-test-visiting "FB_Valve.TcPOU"
    (twincat-st-buffer-test-change-on-disk file "FB_Valve.edited.TcPOU")
    (let (asked)
      (cl-letf (((symbol-function 'ask-user-about-supersession-threat)
                 (lambda (&rest _) (push 'edit asked)))
                ((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (push 'save asked) nil)))
        (goto-char (point-max))
        (insert "// mine\n")
        (should-error (save-buffer))
        (should (equal asked '(save edit)))))
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes
                    (twincat-st-test-fixture "FB_Valve.edited.TcPOU"))))))

(ert-deftest twincat-st-buffer-test-xml-opens-read-only-in-nxml ()
  "The raw-XML command shows the visited file's XML, read-only, in `nxml-mode'."
  (dolist (fixture '("ST_Sample.TcDUT" "E_Colour.TcDUT")) ; LF, CRLF
    (twincat-st-buffer-test-visiting fixture
      (let ((view (current-buffer))
            (xml (call-interactively #'twincat-st-open-xml)))
        (unwind-protect
            (with-current-buffer xml
              (should (eq major-mode 'nxml-mode))
              (should buffer-read-only)
              (should-not (buffer-modified-p))
              (should (equal (buffer-string)
                             (decode-coding-string
                              (twincat-st-test-bytes (twincat-st-test-fixture fixture))
                              'utf-8-with-signature-dos)))
              (should (equal (buffer-local-value 'buffer-file-name view) file)))
          (kill-buffer xml))))))

(ert-deftest twincat-st-buffer-test-xml-shows-the-files-bytes ()
  "The raw XML is the file's bytes as UTF-8, whatever would be detected.
Its BOM and line ending are the buffer's coding system; a file whose
line ends are mixed shows each CR."
  (let ((bytes (encode-coding-string
                "\ufeff<?xml version=\"1.0\" encoding=\"utf-8\"?>\r\n<!-- 90\u00b0 -->\n<a/>\r\n"
                'utf-8-unix)))
    (dolist (case `((,bytes utf-8-with-signature-unix
                            "<?xml version=\"1.0\" encoding=\"utf-8\"?>\r\n<!-- 90\u00b0 -->\n<a/>\r\n")
                    (,(string-replace "\n<a/>" "\r\n<a/>" (substring bytes 3)) utf-8-dos
                     "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n<!-- 90\u00b0 -->\n<a/>\n")))
      (pcase-let ((`(,bytes ,coding ,text) case)
                  (file (make-temp-file "twincat-st-xml-" nil ".TcDUT")))
        (unwind-protect
            (let ((coding-system-for-write 'no-conversion))
              (write-region bytes nil file nil 'quiet)
              (let ((xml (let ((coding-system-for-read 'latin-1))
                           (twincat-st-open-xml file))))
                (unwind-protect
                    (with-current-buffer xml
                      (should (equal (cons coding (buffer-string)) (cons coding text)))
                      (should (eq buffer-file-coding-system coding)))
                  (kill-buffer xml))))
          (delete-file file))))))

(defconst twincat-st-buffer-test-unsupported-xml
  "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<TcPlcObject Version=\"1.1.0.1\">
  <POU Name=\"FB_Idle\" Id=\"{00000000-0000-4000-8000-000000000000}\" SpecialFunc=\"None\">
    <Declaration><![CDATA[FUNCTION_BLOCK FB_Idle]]></Declaration>
    <Implementation>
      <ST><![CDATA[]]></ST>
    </Implementation>
    <Action Name=\"Tick\" Id=\"{00000000-0000-4000-8000-000000000001}\">
      <Implementation>
        <ST><![CDATA[x := x + 1;]]></ST>
      </Implementation>
    </Action>
  </POU>
</TcPlcObject>"
  "An object file of a kind not supported yet: a POU with an action.")

(ert-deftest twincat-st-buffer-test-unsupported-object-is-shown-read-only ()
  "An object file of a kind not supported yet shows as its XML, read-only."
  (let* ((dir (make-temp-file "twincat-st-test-" t))
         (file (expand-file-name "FB_Idle.TcPOU" dir))
         (xml twincat-st-buffer-test-unsupported-xml))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region xml nil file nil 'quiet))
          (let ((buffer (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buffer
                  (should (equal (buffer-string) xml))
                  (should buffer-read-only)
                  (should-not (buffer-modified-p)))
              (kill-buffer buffer))))
      (delete-directory dir t))))

(provide 'twincat-st-buffer-test)
;;; twincat-st-buffer-test.el ends here
