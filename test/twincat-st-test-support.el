;;; twincat-st-test-support.el --- Shared helpers for the twincat-st suites  -*- lexical-binding: t; -*-

;;; Commentary:

;; Loads the package from this checkout (never a stale .elc) and gives
;; the suites the fixtures as exact bytes.  Fixtures live in
;; test/fixtures/ and are written by hand: NAME.TcPOU (.TcDUT, ...) is an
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

(defconst twincat-st-test-body-fixtures
  '("FB_Blinker.TcPOU"  ; function block, LF, ProductVersion; edit: body
    "PRG_Main.TcPOU"    ; program, CRLF, header-only declaration; edit: declaration
    "F_Clamp.TcPOU"     ; function; edit: `]]>' added to the body
    "FB_Quote.TcPOU"    ; CRLF, body holding a split `]]>'; edit: body
    "F_Twice.TcPOU"     ; declaration ending in a comment: the marker
    "FB_Tally.TcPOU")   ; LineIds, one of them stale; edit: body
  "Fixtures of POUs with a body and no members.")

(defconst twincat-st-test-method-fixtures
  '("FB_Pump.TcPOU"     ; methods in nested folders, a pragma before METHOD,
                        ; an empty folder; edit: a method's declaration
    "FB_Valve.TcPOU"    ; CRLF, methods out of name order, LineIds;
                        ; edit: a method's body
    "PRG_Hold.TcPOU"    ; program, methods needing the marker, empty
                        ; body; edit: a method's body after the marker
    "FB_Shape.TcPOU")   ; nested, self-closing and open folders, methods
                        ; and a property, LineIds; edit: a method's body;
                        ; the base of the structural edits
  "Fixtures of POUs with methods.")

(defconst twincat-st-test-property-fixtures
  '("FB_Lamp.TcPOU"     ; properties with Get only, Set only (its declaration
                        ; needing the marker) and both, in a folder; a method;
                        ; LineIds; edit: an accessor's body
    "I_Lamp.TcIO")      ; interface, CRLF: a method, a property with Get in
                        ; a folder, one with Get and Set; edit: a method's
                        ; declaration
  "Fixtures of objects with properties, and of interfaces.")

(defconst twincat-st-test-fixtures
  (append twincat-st-test-declaration-fixtures twincat-st-test-body-fixtures
          twincat-st-test-method-fixtures twincat-st-test-property-fixtures)
  "Every fixture with a view, an edited view and its expected file.")

(defconst twincat-st-test-structural-edits
  '(("FB_Shape.TcPOU" . "add-top")        ; a method above the first
    ("FB_Shape.TcPOU" . "add-middle")     ; a method between two members
    ("FB_Shape.TcPOU" . "add-end")        ; a method with an empty body, last
    ("FB_Shape.TcPOU" . "add-property")   ; a property with `GET'
    ("FB_Shape.TcPOU" . "add-set")        ; a `SET' after a property's `GET'
    ("FB_Shape.TcPOU" . "delete-method")  ; its `LineIds' block stays
    ("FB_Shape.TcPOU" . "delete-property")
    ("FB_Shape.TcPOU" . "rename-method")  ; a deletion and an addition
    ("FB_Shape.TcPOU" . "move-new-folder") ; new nested folders, among
                                          ; siblings, under a self-closing one
    ("FB_Shape.TcPOU" . "new-root-folder") ; a property into a new top folder
    ("FB_Shape.TcPOU" . "empty-folder")   ; a member out of its folder
    ("FB_Shape.TcPOU" . "reorder")        ; the last member moved first
    ("FB_Tally.TcPOU" . "add-method")     ; a memberless POU's first member,
                                          ; dropping its stale `LineIds' block
    ("I_Lamp.TcIO" . "add-method")        ; interface, CRLF, in a new folder
    ("I_Lamp.TcIO" . "add-set"))          ; interface accessor
  "Structural edits, as (FIXTURE . EDIT).
The view NAME.EDIT.view of FIXTURE NAME.EXT must write NAME.EDIT.EXT,
in which each fresh GUID is written `{G}'.")

(defconst twincat-st-test-save-sequences
  '(("FB_Shape.TcPOU" ("FB_Shape.delete-method.view" "FB_Shape.view")
     "FB_Shape.readd-method.TcPOU")     ; `Grow' deleted, then added again
    ("FB_Shape.TcPOU" ("FB_Shape.rename-grow.view" "FB_Shape.view")
     "FB_Shape.readd-method.TcPOU")     ; `Grow' renamed, then renamed back
    ("FB_Lamp.TcPOU" ("FB_Lamp.delete-get.view" "FB_Lamp.view")
     "FB_Lamp.readd-get.TcPOU"))        ; `Level''s `GET' deleted, then added
  "Edits saved one after another, as (FIXTURE VIEWS EXPECTED).
Each of VIEWS, fixture names, is written onto what the one before it
wrote, the first onto FIXTURE; the last must write EXPECTED, in which
each fresh GUID is written `{G}'.")

(defun twincat-st-test-structural-files (edit)
  "Return the view and expected file of the structural EDIT, (FIXTURE . NAME)."
  (let ((fixture (car edit)))
    (list (twincat-st-test-sibling fixture (concat "." (cdr edit) ".view"))
          (twincat-st-test-sibling fixture (concat "." (cdr edit) "."
                                                   (file-name-extension fixture))))))

(defconst twincat-st-test-guid-regexp
  "{[[:xdigit:]]\\{8\\}-[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{12\\}}"
  "Any braced GUID.")

(defun twincat-st-test-mask-guids (written original)
  "Return WRITTEN with each GUID not in ORIGINAL replaced by `{G}'.
Each such fresh GUID must be a lowercase braced v4 GUID, and no two the
same, or the test fails."
  (let (fresh)
    (prog1 (replace-regexp-in-string
            twincat-st-test-guid-regexp
            (lambda (guid)
              (if (string-search guid original)
                  guid
                (should (string-match-p
                         "\\`{[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}}\\'"
                         guid))
                (should-not (member guid fresh))
                (push guid fresh)
                "{G}"))
            written t t))))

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
