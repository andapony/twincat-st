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
  "Saving makes a backup holding the file's XML from before the save."
  (twincat-st-buffer-test-visiting "ST_Sample.TcDUT"
    (erase-buffer)
    (insert (twincat-st-test-text (twincat-st-test-sibling "ST_Sample.TcDUT" ".edited.view")))
    (save-buffer)
    (should (equal (twincat-st-test-bytes (make-backup-file-name file))
                   (twincat-st-test-bytes (twincat-st-test-fixture "ST_Sample.TcDUT"))))))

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

(ert-deftest twincat-st-buffer-test-unsupported-object-is-shown-read-only ()
  "An object file of a kind not supported yet shows as its XML, read-only."
  (let* ((dir (make-temp-file "twincat-st-test-" t))
         (file (expand-file-name "FB_Idle.TcPOU" dir))
         (xml "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<TcPlcObject Version=\"1.1.0.1\">
  <POU Name=\"FB_Idle\" Id=\"{00000000-0000-4000-8000-000000000000}\" SpecialFunc=\"None\">
    <Declaration><![CDATA[FUNCTION_BLOCK FB_Idle]]></Declaration>
    <Implementation>
      <ST><![CDATA[]]></ST>
    </Implementation>
    <Property Name=\"Busy\" Id=\"{00000000-0000-4000-8000-000000000001}\">
      <Declaration><![CDATA[PROPERTY Busy : BOOL]]></Declaration>
      <Get Name=\"Get\" Id=\"{00000000-0000-4000-8000-000000000002}\">
        <Declaration><![CDATA[VAR
END_VAR
]]></Declaration>
        <Implementation>
          <ST><![CDATA[Busy := FALSE;]]></ST>
        </Implementation>
      </Get>
    </Property>
  </POU>
</TcPlcObject>"))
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
