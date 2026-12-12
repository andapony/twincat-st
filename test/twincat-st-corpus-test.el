;;; twincat-st-corpus-test.el --- The round trip over real TwinCAT code  -*- lexical-binding: t; -*-

;;; Commentary:

;; Wherever `TWINCAT_ST_CORPUS' names directories (colon-separated),
;; every object file of a supported kind under them must round-trip:
;; the unchanged view writes back byte-identical, and every section
;; reads back exactly.  Kinds not supported yet are skipped and
;; counted by kind.  Skipped when the variable is unset.
;;
;; The corpus is company code: a failure names the file and the
;; section only, never a byte of its content.

;;; Code:

(require 'twincat-st-test-support
         (expand-file-name "twincat-st-test-support.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;;; The check

(defconst twincat-st-corpus-file-regexp "\\.Tc\\(?:POU\\|DUT\\|GVL\\|IO\\)\\'"
  "Names of object files.")

(defun twincat-st-corpus-files (directory)
  "Return the object files under DIRECTORY, sorted.
Directories whose names start with a dot (`.git', agent worktrees
under `.claude') are not entered."
  (sort (directory-files-recursively
         directory twincat-st-corpus-file-regexp nil
         (lambda (dir)
           (not (string-prefix-p "." (file-name-nondirectory dir)))))
        #'string<))

(defun twincat-st-corpus-section-at (object pos)
  "Return the key of OBJECT's section around byte POS, or nil."
  (twincat-st--section-key
   (cl-find-if (lambda (section)
                 (<= (twincat-st--section-beg section) pos
                     (twincat-st--section-end section)))
               (twincat-st--object-sections object))))

(defun twincat-st-corpus-read-back (file object view)
  "Return failures reading OBJECT's sections back from VIEW, naming FILE."
  (let ((texts (twincat-st--parse-view view object))
        failures)
    (dolist (section (twincat-st--object-sections object))
      (let* ((key (twincat-st--section-key section))
             (text (assoc key texts)))
        (cond
         ((not text)
          (push (format "%s: section %S is missing on read-back" file key)
                failures))
         ((not (equal (twincat-st--norm (cdr text))
                      (twincat-st--norm (twincat-st--section-text section))))
          (push (format "%s: section %S reads back changed" file key)
                failures)))))
    (dolist (text texts)
      (unless (cl-find (car text) (twincat-st--object-sections object)
                       :key #'twincat-st--section-key :test #'equal)
        (push (format "%s: section %S is read back but not in the file"
                      file (car text))
              failures)))
    (nreverse failures)))

(defun twincat-st-corpus-check-file (file)
  "Round-trip FILE.
Return `(skipped KIND)' if its kind isn't supported yet, else a list
of failure messages, each naming FILE and a section only."
  (let ((bytes (twincat-st-test-bytes file)))
    (condition-case err
        (let* ((view (twincat-st-view bytes))
               (object (twincat-st--read-object bytes))
               (failures (twincat-st-corpus-read-back file object view))
               (written (twincat-st-write view bytes))
               (diff (compare-strings written nil nil bytes nil nil)))
          (if (eq diff t)
              failures
            (let ((key (twincat-st-corpus-section-at object (1- (abs diff)))))
              (append failures
                      (list (if key
                                (format "%s: not byte-identical, first in section %S"
                                        file key)
                              (format "%s: not byte-identical, first outside any section"
                                      file)))))))
      (twincat-st-unsupported (list 'skipped (cadr err)))
      ;; The messages of these errors may quote the file: name the
      ;; file and the place in the view only.
      (twincat-st-refused
       (list (format "%s: the view is refused at its line %d"
                     file (1+ (cl-count ?\n (twincat-st-view bytes)
                                        :end (1- (nth 2 err)))))))
      (twincat-st-error (list (format "%s: unreadable" file))))))

(defun twincat-st-corpus-check (directories)
  "Round-trip every object file under DIRECTORIES.
Return a plist: :checked, the number of files checked; :skipped, an
alist of (KIND . COUNT) for the files of kinds not supported yet;
:failures, a message per failing file, naming it and the section."
  (let ((checked 0) skipped failures)
    (dolist (directory directories)
      (dolist (file (twincat-st-corpus-files directory))
        (let ((outcome (twincat-st-corpus-check-file file)))
          (cond
           ((eq (car-safe outcome) 'skipped)
            (let ((count (assq (cadr outcome) skipped)))
              (if count
                  (cl-incf (cdr count))
                (push (cons (cadr outcome) 1) skipped))))
           (t (cl-incf checked)
              (setq failures (append (reverse outcome) failures)))))))
    (list :checked checked
          :skipped (sort skipped :key #'car)
          :failures (nreverse failures))))

;;;; The check, on hand-written object files

(ert-deftest twincat-st-corpus-test-checks-every-object-file ()
  "Every object file under the directories is checked."
  (let ((result (twincat-st-corpus-check
                 (list (expand-file-name "fixtures" twincat-st-test-directory)))))
    (should (equal (plist-get result :checked) 26))
    (should (equal (plist-get result :skipped) nil))
    (should (equal (plist-get result :failures) nil))))

(defconst twincat-st-corpus-test-pou
  "﻿<?xml version=\"1.0\" encoding=\"utf-8\"?>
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
</TcPlcObject>"
  "An object file of a kind not supported yet.")

(defmacro twincat-st-corpus-test-with-directory (var files &rest body)
  "Bind VAR to a temporary directory holding FILES, run BODY, delete it.
FILES is a list of (NAME . TEXT); NAME may contain directories."
  (declare (indent 2))
  `(let ((,var (make-temp-file "twincat-st-corpus-" t)))
     (unwind-protect
         (progn
           (dolist (file ,files)
             (let ((name (expand-file-name (car file) ,var)))
               (make-directory (file-name-directory name) t)
               (let ((coding-system-for-write 'no-conversion))
                 (write-region (encode-coding-string (cdr file) 'utf-8-unix)
                               nil name nil 'quiet))))
           ,@body)
       (delete-directory ,var t))))

(ert-deftest twincat-st-corpus-test-unsupported-kinds-are-skipped-and-counted ()
  "Files of kinds not supported yet are counted by kind, not checked."
  (twincat-st-corpus-test-with-directory dir
      (list (cons "POUs/PRG_A.TcPOU" twincat-st-corpus-test-pou)
            (cons "POUs/PRG_B.TcPOU" twincat-st-corpus-test-pou)
            (cons "GVLs/GVL_Demo.TcGVL"
                  (twincat-st-test-text (twincat-st-test-fixture "GVL_Demo.TcGVL"))))
    (let ((result (twincat-st-corpus-check (list dir))))
      (should (equal (plist-get result :checked) 1))
      (should (equal (plist-get result :skipped) '((property . 2))))
      (should (equal (plist-get result :failures) nil)))))

(ert-deftest twincat-st-corpus-test-dot-directories-are-not-entered ()
  "Copies under `.git' or `.claude' worktrees are not the corpus."
  (twincat-st-corpus-test-with-directory dir
      (list (cons "PRG_A.TcPOU" twincat-st-corpus-test-pou)
            (cons ".claude/worktrees/x/PRG_A.TcPOU" twincat-st-corpus-test-pou)
            (cons ".git/PRG_A.TcPOU" twincat-st-corpus-test-pou))
    (should (equal (plist-get (twincat-st-corpus-check (list dir)) :skipped)
                   '((property . 1))))))

(defconst twincat-st-corpus-test-secret "Sekrit_Pump_Interlock"
  "Content that a failure message must never show.")

(defun twincat-st-corpus-test-gvl (declaration)
  "Return a GVL object file whose declaration is DECLARATION."
  (concat "﻿<?xml version=\"1.0\" encoding=\"utf-8\"?>
<TcPlcObject Version=\"1.1.0.1\">
  <GVL Name=\"GVL_X\" Id=\"{00000000-0000-4000-8000-000000000001}\">
    <Declaration><![CDATA[" declaration "]]></Declaration>
  </GVL>
</TcPlcObject>"))

(ert-deftest twincat-st-corpus-test-refused-view-names-file-and-line ()
  "A view that can't be written back fails naming the file and the line."
  (twincat-st-corpus-test-with-directory dir
      (list (cons "GVL_X.TcGVL"
                  (twincat-st-corpus-test-gvl
                   (concat "VAR_GLOBAL\nEND_METHOD\n" twincat-st-corpus-test-secret
                           " : INT;\nEND_VAR\n"))))
    (should (equal (plist-get (twincat-st-corpus-check (list dir)) :failures)
                   (list (concat (expand-file-name "GVL_X.TcGVL" dir)
                                 ": the view is refused at its line 2"))))))

(ert-deftest twincat-st-corpus-test-unreadable-file-names-file-only ()
  "An object file the core can't read fails naming the file only."
  (twincat-st-corpus-test-with-directory dir
      (list (cons "GVL_X.TcGVL"
                  (concat "<" twincat-st-corpus-test-secret ">")))
    (let ((result (twincat-st-corpus-check (list dir))))
      (should (equal (plist-get result :checked) 1))
      (should (equal (plist-get result :failures)
                     (list (concat (expand-file-name "GVL_X.TcGVL" dir)
                                   ": unreadable")))))))

(ert-deftest twincat-st-corpus-test-lossy-view-names-file-and-section ()
  "A view that loses a section's text fails naming file and section only."
  (twincat-st-corpus-test-with-directory dir
      (list (cons "GVL_X.TcGVL"
                  (twincat-st-corpus-test-gvl
                   (concat "VAR_GLOBAL\n" twincat-st-corpus-test-secret
                           " : INT;\nEND_VAR\n"))))
    (cl-letf (((symbol-function 'twincat-st-view)
               (lambda (_bytes) "VAR_GLOBAL\nEND_VAR\n")))
      (let ((file (expand-file-name "GVL_X.TcGVL" dir)))
        (should (equal (plist-get (twincat-st-corpus-check (list dir)) :failures)
                       (list (concat file ": section (declaration) reads back changed")
                             (concat file ": not byte-identical, first in section (declaration)"))))))))

;;;; The corpus

(defun twincat-st-corpus-directories ()
  "Return the directories `TWINCAT_ST_CORPUS' names, or nil."
  (let ((value (getenv "TWINCAT_ST_CORPUS")))
    (and value (split-string value ":" t))))

(defun twincat-st-corpus-summary (result)
  "Return a one-line summary of the corpus check RESULT: counts only."
  (format "corpus: %d checked, %d failed; skipped by kind: %s"
          (plist-get result :checked)
          (length (plist-get result :failures))
          (if (plist-get result :skipped)
              (mapconcat (lambda (kind) (format "%s %d" (car kind) (cdr kind)))
                         (plist-get result :skipped) ", ")
            "none")))

(ert-deftest twincat-st-corpus-test-round-trip ()
  "Every corpus file of a supported kind round-trips exactly."
  (let ((directories (twincat-st-corpus-directories)))
    (unless directories
      (ert-skip "TWINCAT_ST_CORPUS is not set"))
    (dolist (directory directories)
      (unless (file-directory-p directory)
        (ert-fail (format "TWINCAT_ST_CORPUS names no directory %s" directory))))
    (let ((result (twincat-st-corpus-check directories)))
      (message "%s" (twincat-st-corpus-summary result))
      (should (> (plist-get result :checked) 0))
      (should (equal (plist-get result :failures) nil)))))

(provide 'twincat-st-corpus-test)
;;; twincat-st-corpus-test.el ends here
