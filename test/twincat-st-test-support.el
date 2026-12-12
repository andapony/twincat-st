;;; twincat-st-test-support.el --- Shared helpers for the twincat-st suites  -*- lexical-binding: t; -*-

;;; Commentary:

;; Loads the package from this checkout (never a stale .elc) and gives
;; the suites the fixtures as exact bytes.  Fixtures live in
;; test/fixtures/ and are written by hand: NAME.TcDUT/.TcGVL is an
;; object file, NAME.view its ST view, NAME.edited.view an edited view
;; and NAME.edited.TcXXX the exact file that edit must write.

;;; Code:

(require 'ert)

(defconst twincat-st-test-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The test/ directory of this checkout.")

(defconst twincat-st-test-root
  (file-name-directory (directory-file-name twincat-st-test-directory))
  "The root of this checkout.")

(let ((load-prefer-newer t))
  (dolist (file '("twincat-st-mode.el" "twincat-st.el"))
    (load (expand-file-name file twincat-st-test-root) nil :nomessage :nosuffix)))

(defun twincat-st-test-fixture (name)
  "Return the absolute file name of fixture NAME."
  (expand-file-name (concat "fixtures/" name) twincat-st-test-directory))

(defun twincat-st-test-bytes (file)
  "Return FILE's contents as a unibyte string, untouched."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion))
      (insert-file-contents-literally file))
    (buffer-string)))

(defun twincat-st-test-text (file)
  "Return FILE's contents decoded as UTF-8 text with LF line ends."
  (decode-coding-string (twincat-st-test-bytes file) 'utf-8-unix))

(defconst twincat-st-test-declaration-fixtures
  '("ST_Sample.TcDUT"   ; DUT, LF, ProductVersion, declaration ends in a newline
    "E_Colour.TcDUT"    ; DUT, CRLF, no ProductVersion, no final newline
    "GVL_Demo.TcGVL"    ; GVL, LF, no ProductVersion, no final newline
    "GVL_Limits.TcGVL") ; GVL, CRLF, ProductVersion, declaration ends in a newline
  "Fixtures of declaration-only objects.")

(defun twincat-st-test-sibling (fixture suffix)
  "Return the fixture named like FIXTURE with its extension replaced.
SUFFIX replaces the extension, e.g. \".view\" or \".edited.view\"."
  (twincat-st-test-fixture (concat (file-name-sans-extension fixture) suffix)))

(defun twincat-st-test-edited (fixture)
  "Return the expected file for FIXTURE's edited view."
  (twincat-st-test-sibling
   fixture (concat ".edited." (file-name-extension fixture))))

(defmacro twincat-st-test-with-temp-copy (var fixture &rest body)
  "Bind VAR to a temporary copy of FIXTURE, run BODY, delete the copy."
  (declare (indent 2))
  (let ((dir (make-symbol "dir")))
    `(let* ((,dir (make-temp-file "twincat-st-test-" t))
            (,var (expand-file-name ,fixture ,dir)))
       (unwind-protect
           (progn (copy-file (twincat-st-test-fixture ,fixture) ,var)
                  ,@body)
         (delete-directory ,dir t)))))

(provide 'twincat-st-test-support)
;;; twincat-st-test-support.el ends here
