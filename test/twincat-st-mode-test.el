;;; twincat-st-mode-test.el --- The editing mode, at the buffer seam  -*- lexical-binding: t; -*-

;;; Commentary:

;; What a buffer in `twincat-st-mode' shows and does: faces (read with
;; `get-text-property'), comments, indentation, imenu, outline folding
;; and `which-function'.  The fixtures are plain `.st' views, written
;; by hand.  Run with `make check'.

;;; Code:

(require 'twincat-st-test-support
         (expand-file-name "twincat-st-test-support.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defmacro twincat-st-mode-test-with-text (text &rest body)
  "Run BODY in a `twincat-st-mode' buffer holding TEXT, fontified.
The buffer is fontified at `font-lock-maximum-decoration' as bound
around the call; point is at the start."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (twincat-st-mode)
     (font-lock-ensure)
     (goto-char (point-min))
     ,@body))

(defun twincat-st-mode-test-face (needle &optional nth)
  "Return the face at the start of the NTH (default 1st) NEEDLE.
NEEDLE is matched case-sensitively in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (dotimes (_ (or nth 1))
        (search-forward needle)))
    (get-text-property (match-beginning 0) 'face)))

(defun twincat-st-mode-test-in-comment-p (needle)
  "Return non-nil if the first NEEDLE is inside a comment."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (search-forward needle))
    (nth 4 (syntax-ppss (match-beginning 0)))))

(ert-deftest twincat-st-mode-test-nested-comment-is-one-comment ()
  "A `(* *)' comment holding another is one comment, to its own end."
  (twincat-st-mode-test-with-text "(* outer (* inner *) still IF x THEN *)\nafter := 1;\n"
    (dolist (needle '("outer" "inner" "still" "IF" "THEN"))
      (should (equal (list needle
                           (and (twincat-st-mode-test-in-comment-p needle) t)
                           (twincat-st-mode-test-face needle))
                     (list needle t 'font-lock-comment-face))))
    (should-not (twincat-st-mode-test-in-comment-p "after"))))

(ert-deftest twincat-st-mode-test-line-comment-holding-keywords ()
  "A `//' comment runs to the end of the line, keywords and all."
  (twincat-st-mode-test-with-text "x := 1; // IF (* END_IF\nEND_VAR\n"
    (should (twincat-st-mode-test-in-comment-p "IF"))
    (should (eq (twincat-st-mode-test-face "IF") 'font-lock-comment-face))
    (should-not (twincat-st-mode-test-in-comment-p "END_VAR"))))

(ert-deftest twincat-st-mode-test-strings ()
  "Single- and double-quoted strings are strings; `$' escapes a quote."
  (twincat-st-mode-test-with-text "s := 'it$'s (* IF'; w := \"END_IF\";\n"
    (should (eq (twincat-st-mode-test-face "IF") 'font-lock-string-face))
    (should (eq (twincat-st-mode-test-face "END_IF") 'font-lock-string-face))
    (should-not (twincat-st-mode-test-in-comment-p "w :="))))

(defconst twincat-st-mode-test-faces
  ;; (TEXT NEEDLE FACE LEVEL): in a buffer holding TEXT, the first
  ;; NEEDLE has FACE from decoration LEVEL up, and not below it.
  '(;; Structure, modifiers, control flow, END_...
    ("IF x THEN\n\ty := 1;\nEND_IF\n" "IF" font-lock-keyword-face 1)
    ("IF x THEN\n\ty := 1;\nEND_IF\n" "THEN" font-lock-keyword-face 1)
    ("IF x THEN\n\ty := 1;\nEND_IF\n" "END_IF" font-lock-keyword-face 1)
    ("CASE n OF\n1:\n\tx := 1;\nEND_CASE\n" "OF" font-lock-keyword-face 1)
    ("FOR i := 1 TO 9 BY 2 DO\nEND_FOR\n" "BY" font-lock-keyword-face 1)
    ("VAR_INPUT CONSTANT\n\tn : INT;\nEND_VAR\n" "VAR_INPUT" font-lock-keyword-face 1)
    ("VAR_INPUT CONSTANT\n\tn : INT;\nEND_VAR\n" "CONSTANT" font-lock-keyword-face 1)
    ("VAR_INPUT CONSTANT\n\tn : INT;\nEND_VAR\n" "END_VAR" font-lock-keyword-face 1)
    ("METHOD PUBLIC Spin : BOOL\n" "METHOD" font-lock-keyword-face 1)
    ("METHOD PUBLIC Spin : BOOL\n" "PUBLIC" font-lock-keyword-face 1)
    ("FUNCTION_BLOCK ABSTRACT FB_A EXTENDS FB_B\n" "ABSTRACT" font-lock-keyword-face 1)
    ("FUNCTION_BLOCK ABSTRACT FB_A EXTENDS FB_B\n" "EXTENDS" font-lock-keyword-face 1)
    ("TYPE ST_A :\nSTRUCT\n\tn : INT;\nEND_STRUCT\nEND_TYPE\n" "END_STRUCT" font-lock-keyword-face 1)
    ("RETURN;\n" "RETURN" font-lock-keyword-face 1)
    ;; Word operators
    ("x := a AND_THEN NOT b;\n" "AND_THEN" font-lock-operator-face 1)
    ("x := a AND_THEN NOT b;\n" "NOT" font-lock-operator-face 1)
    ("x := a MOD 2 XOR b;\n" "MOD" font-lock-operator-face 1)
    ;; Types: elementary, declared, ARRAY ... OF, POINTER TO, REFERENCE TO
    ("VAR\n\tn : INT;\nEND_VAR\n" "INT" font-lock-type-face 2)
    ("VAR\n\tt : FB_Widget;\nEND_VAR\n" "FB_Widget" font-lock-type-face 2)
    ("VAR\n\ta : ARRAY [0..1] OF REAL;\nEND_VAR\n" "ARRAY" font-lock-type-face 2)
    ("VAR\n\ta : ARRAY [0..1] OF REAL;\nEND_VAR\n" "OF" font-lock-type-face 2)
    ("VAR\n\ta : ARRAY [0..1] OF ST_Item;\nEND_VAR\n" "ST_Item" font-lock-type-face 2)
    ("VAR\n\tp : POINTER TO ST_Item;\nEND_VAR\n" "POINTER" font-lock-type-face 2)
    ("VAR\n\tp : POINTER TO ST_Item;\nEND_VAR\n" "TO" font-lock-type-face 2)
    ("VAR\n\tp : POINTER TO ST_Item;\nEND_VAR\n" "ST_Item" font-lock-type-face 2)
    ("VAR\n\tr : REFERENCE TO ST_Item;\nEND_VAR\n" "REFERENCE" font-lock-type-face 2)
    ("METHOD Peek : ST_Item\n" "ST_Item" font-lock-type-face 2)
    ("FUNCTION_BLOCK FB_A EXTENDS FB_B IMPLEMENTS I_C\n" "FB_B" font-lock-type-face 2)
    ("FUNCTION_BLOCK FB_A EXTENDS FB_B IMPLEMENTS I_C\n" "I_C" font-lock-type-face 2)
    ;; Constants: TRUE, FALSE, typed and time literals
    ("b := TRUE;\n" "TRUE" font-lock-constant-face 2)
    ("b := FALSE;\n" "FALSE" font-lock-constant-face 2)
    ("t := T#5S;\n" "T#5S" font-lock-constant-face 2)
    ("h := 16#FF;\n" "16#FF" font-lock-constant-face 2)
    ("i := INT#5;\n" "INT#5" font-lock-constant-face 2)
    ;; Numbers
    ("x := 42 + 1.5;\n" "42" font-lock-number-face 2)
    ("x := 42 + 1.5;\n" "1.5" font-lock-number-face 2)
    ;; Pragmas
    ("{attribute 'hide'}\nMETHOD Spin\n" "{attribute" font-lock-preprocessor-face 2)
    ;; Names being defined
    ("FUNCTION_BLOCK ABSTRACT FB_A EXTENDS FB_B\n" "FB_A" font-lock-function-name-face 3)
    ("METHOD PUBLIC Spin : BOOL\n" "Spin" font-lock-function-name-face 3)
    ("PROPERTY Count : INT\n" "Count" font-lock-function-name-face 3)
    ("TYPE ST_A :\nSTRUCT\n\tn : INT;\nEND_STRUCT\nEND_TYPE\n" "ST_A" font-lock-function-name-face 3)
    ;; Variables being declared
    ("VAR\n\tcount, total : INT;\nEND_VAR\n" "count" font-lock-variable-name-face 3)
    ("VAR\n\tcount, total : INT;\nEND_VAR\n" "total" font-lock-variable-name-face 3)
    ("VAR\n\tinput AT %I* : BOOL;\nEND_VAR\n" "input" font-lock-variable-name-face 3)
    ("TYPE ST_A :\nSTRUCT\n\tn : INT;\nEND_STRUCT\nEND_TYPE\n" "n :" font-lock-variable-name-face 3)
    ;; Built-ins
    ("THIS^.p := ADR(x);\n" "THIS" font-lock-builtin-face 3)
    ("THIS^.p := ADR(x);\n" "ADR" font-lock-builtin-face 3)
    ("SUPER^.Run(n := SIZEOF(x));\n" "SUPER" font-lock-builtin-face 3)
    ("SUPER^.Run(n := SIZEOF(x));\n" "SIZEOF" font-lock-builtin-face 3)
    ("p := __NEW(INT); __DELETE(p);\n" "__NEW" font-lock-builtin-face 3)
    ("p := __NEW(INT); __DELETE(p);\n" "__DELETE" font-lock-builtin-face 3)
    ("ok := __ISVALIDREF(r);\n" "__ISVALIDREF" font-lock-builtin-face 3)
    ("r REF= x;\n" "REF=" font-lock-builtin-face 3)
    ;; Calls
    ("timer(IN := TRUE);\n" "timer" font-lock-function-call-face 3)
    ("widget.Spin(times := 2);\n" "Spin" font-lock-function-call-face 3)
    ("x := F_Twice (n);\n" "F_Twice" font-lock-function-call-face 3)
    ;; The view's reserved lines, over any keyword face
    ("METHOD Spin\nEND_METHOD\n" "END_METHOD" shadow 1)
    ("PROPERTY P : INT\nGET\nEND_GET\nSET\nEND_SET\nEND_PROPERTY\n" "GET" shadow 1)
    ("PROPERTY P : INT\nGET\nEND_GET\nSET\nEND_SET\nEND_PROPERTY\n" "END_GET" shadow 1)
    ("PROPERTY P : INT\nGET\nEND_GET\nSET\nEND_SET\nEND_PROPERTY\n" "SET" shadow 1)
    ("PROPERTY P : INT\nGET\nEND_GET\nSET\nEND_SET\nEND_PROPERTY\n" "END_SET" shadow 1)
    ("PROPERTY P : INT\nGET\nEND_GET\nSET\nEND_SET\nEND_PROPERTY\n" "END_PROPERTY" shadow 1)
    ("FUNCTION_BLOCK FB_A\nEND_FUNCTION_BLOCK\n" "END_FUNCTION_BLOCK" shadow 1)
    ("PROGRAM P\nEND_PROGRAM\n" "END_PROGRAM" shadow 1)
    ("FUNCTION F : INT\nEND_FUNCTION\n" "END_FUNCTION" shadow 1)
    ("INTERFACE I_A\nEND_INTERFACE\n" "END_INTERFACE" shadow 1)
    ("{folder 'Api\\Commands'}\nMETHOD Spin\n" "{folder" shadow 1)
    ("{folder 'Api\\Commands'}\nMETHOD Spin\n" "Commands" shadow 1))
  "Every class in the spec's highlighting table, with an example.")

(ert-deftest twincat-st-mode-test-faces-at-each-level-in-either-case ()
  "Each class gets its face from its decoration level up, in any case."
  (dolist (entry twincat-st-mode-test-faces)
    (pcase-let ((`(,text ,needle ,face ,from) entry))
      (dolist (transform (list #'upcase #'downcase))
        (dolist (level '(1 2 3))
          (let ((font-lock-maximum-decoration level))
            (twincat-st-mode-test-with-text (funcall transform text)
              (let ((got (twincat-st-mode-test-face (funcall transform needle))))
                (should (equal (list (funcall transform needle) level
                                     (if (>= level from) got (eq got face)))
                               (list (funcall transform needle) level
                                     (if (>= level from) face nil))))))))))))

(ert-deftest twincat-st-mode-test-body-marker ()
  "The `(*@ body *)' line is in the comment-delimiter face at every level."
  (dolist (level '(1 2 3))
    (let ((font-lock-maximum-decoration level))
      (twincat-st-mode-test-with-text "METHOD Reset\n// why\n(*@ body *)\nn := 0;\nEND_METHOD\n"
        (should (eq (twincat-st-mode-test-face "(*@") 'font-lock-comment-delimiter-face))
        (should (eq (twincat-st-mode-test-face "body") 'font-lock-comment-delimiter-face))
        (should (eq (twincat-st-mode-test-face "why") 'font-lock-comment-face))))))

(ert-deftest twincat-st-mode-test-nothing-highlighted-in-comments-or-strings ()
  "Keywords, pragmas and reserved words in comments and strings stay plain."
  (twincat-st-mode-test-with-text
      "// {attribute 'x'} END_METHOD IF\ns := 'TRUE {folder} END_IF';\n(* METHOD Spin\nEND_METHOD *)\n"
    (should (eq (twincat-st-mode-test-face "{attribute") 'font-lock-comment-face))
    (should (eq (twincat-st-mode-test-face "END_METHOD") 'font-lock-comment-face))
    (should (eq (twincat-st-mode-test-face "TRUE") 'font-lock-string-face))
    (should (eq (twincat-st-mode-test-face "{folder") 'font-lock-string-face))
    (should (eq (twincat-st-mode-test-face "Spin") 'font-lock-comment-face))
    (should (eq (twincat-st-mode-test-face "END_METHOD" 2) 'font-lock-comment-face))))

;;;; Indentation

(defun twincat-st-mode-test-reindented (text)
  "Return TEXT with every line's indentation removed, then re-indented."
  (with-temp-buffer
    (insert (replace-regexp-in-string "^[ \t]+" "" text))
    (twincat-st-mode)
    (indent-region (point-min) (point-max))
    (buffer-string)))

(defmacro twincat-st-mode-test-indentation (name doc &rest lines)
  "Define test NAME: LINES, joined, are what re-indenting gives.
DOC is its docstring.  Indentation in LINES is written with tabs."
  (declare (indent 1) (doc-string 2))
  `(ert-deftest ,name ()
     ,doc
     (let ((text (concat (mapconcat #'identity ',lines "\n") "\n")))
       (should (equal (twincat-st-mode-test-reindented text) text)))))

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-if
  "IF, ELSIF and ELSE indent their branches one tab; nested IFs nest."
  "IF a THEN"
  "	x := 1;"
  "ELSIF b THEN"
  "	IF c THEN"
  "		x := 2;"
  "	END_IF"
  "ELSE"
  "	x := 3;"
  "END_IF"
  "y := x;")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-lowercase
  "Indentation does not depend on case."
  "if a then"
  "	x := 1;"
  "else"
  "	x := 3;"
  "end_if")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-case
  "CASE labels are one tab in, their statements two; ELSE is as CASE."
  "CASE n OF"
  "	0:"
  "		x := 1;"
  "		y := 2;"
  "	1, 2:"
  "		IF a THEN"
  "			x := 3;"
  "		END_IF"
  "	E_Colour.Red:	x := 4;"
  "		y := 5;"
  "ELSE"
  "	x := 0;"
  "	y := 0;"
  "END_CASE"
  "z := x;")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-loops
  "FOR, WHILE and REPEAT indent their bodies one tab."
  "FOR i := 1 TO 10 BY 2 DO"
  "	WHILE a DO"
  "		a := FALSE;"
  "	END_WHILE"
  "END_FOR"
  "REPEAT"
  "	i := i + 1;"
  "UNTIL i > 10"
  "END_REPEAT"
  "x := i;")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-continuations
  "Continued statements and call arguments go one tab further in."
  "IF a"
  "	AND b"
  "THEN"
  "	fb(IN := TRUE,"
  "		msg := 'IF a THEN WHILE (',"
  "		PT := T#1S);"
  "	x := a"
  "		OR b;"
  "END_IF")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-var-blocks
  "VAR blocks are at column 0, their declarations one tab in."
  "FUNCTION_BLOCK FB_A"
  "VAR_INPUT"
  "	enable	: BOOL;"
  "END_VAR"
  "VAR CONSTANT"
  "	{attribute 'hide'}"
  "	Max	: INT := 8;"
  "	levels	: ARRAY [0..1] OF REAL := ["
  "		1.0,"
  "		2.0];"
  "END_VAR"
  "x := Max;"
  "END_FUNCTION_BLOCK")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-dut
  "A DUT's STRUCT is at column 0, its members one tab in; so is an enum."
  "TYPE ST_A :"
  "STRUCT"
  "	n	: INT;"
  "END_STRUCT"
  "END_TYPE")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-enum
  "An enum's values are one tab in."
  "{attribute 'qualified_only'}"
  "TYPE E_Colour :"
  "("
  "	Red := 0,"
  "	Green"
  ") INT;"
  "END_TYPE")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-members
  "Methods, properties and accessors keep their bodies at column 0."
  "FUNCTION_BLOCK FB_A"
  "VAR"
  "	n	: INT;"
  "END_VAR"
  ""
  "{folder 'Api'}"
  "{attribute 'hide'}"
  "METHOD PUBLIC Spin : BOOL"
  "VAR_INPUT"
  "	times	: INT;"
  "END_VAR"
  "IF times > 0 THEN"
  "	n := n + times;"
  "END_IF"
  "Spin := TRUE;"
  "END_METHOD"
  ""
  "METHOD Reset // back to the start"
  "n := 0;"
  "END_METHOD"
  ""
  "PROPERTY Count : INT"
  "GET"
  "VAR"
  "END_VAR"
  "Count := n;"
  "END_GET"
  "SET"
  "VAR"
  "END_VAR"
  "n := Count;"
  "END_SET"
  "END_PROPERTY"
  ""
  "n := n + 1;"
  "END_FUNCTION_BLOCK")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-interface
  "An interface's members are at column 0."
  "INTERFACE I_Gadget EXTENDS __SYSTEM.IQueryInterface"
  ""
  "METHOD Wiggle : BOOL"
  "VAR_INPUT"
  "	amount	: REAL;"
  "END_VAR"
  "END_METHOD"
  "END_INTERFACE")

(twincat-st-mode-test-indentation twincat-st-mode-test-indent-gvl
  "A GVL's globals are one tab in, after a comment at column 0."
  "// Shared settings"
  "{attribute 'qualified_only'}"
  "VAR_GLOBAL CONSTANT"
  "	MaxItems	: INT := 8;"
  "END_VAR")

(ert-deftest twincat-st-mode-test-indent-leaves-comment-text ()
  "Lines inside a block comment, its closing line too, stay as written."
  (let ((text "IF a THEN\n\t(* first\n  second\n*)\n\tx := 1;\nEND_IF\n"))
    (with-temp-buffer
      (insert text)
      (twincat-st-mode)
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) text)))))

(ert-deftest twincat-st-mode-test-indent-uses-tabs ()
  "Indentation is tabs of width 4, one per level."
  (with-temp-buffer
    (twincat-st-mode)
    (should indent-tabs-mode)
    (should (= tab-width 4))
    (insert "IF a THEN\nIF b THEN\nx := 1;")
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string) "IF a THEN\n\tIF b THEN\n\t\tx := 1;"))))

(ert-deftest twincat-st-mode-test-indent-keeps-declaration-columns ()
  "Re-indenting a VAR block changes only each line's leading indentation."
  (should (equal (twincat-st-mode-test-reindented
                  "VAR\n  a   :  INT;\t// x\n     bb\t: BOOL :=  TRUE;\nEND_VAR\n")
                 "VAR\n\ta   :  INT;\t// x\n\tbb\t: BOOL :=  TRUE;\nEND_VAR\n")))

(ert-deftest twincat-st-mode-test-reindenting-the-fixture-changes-nothing ()
  "Re-indenting an already-indented view leaves it as it was."
  (let ((text (twincat-st-test-text (twincat-st-test-fixture "FB_Editing.st"))))
    (with-temp-buffer
      (insert text)
      (twincat-st-mode)
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) text)))))

;;;; Navigation

(defmacro twincat-st-mode-test-with-fixture (fixture &rest body)
  "Run BODY in a `twincat-st-mode' buffer holding the text of FIXTURE."
  (declare (indent 1))
  `(with-temp-buffer
     (insert (twincat-st-test-text (twincat-st-test-fixture ,fixture)))
     (twincat-st-mode)
     (goto-char (point-min))
     ,@body))

(defun twincat-st-mode-test-goto (line)
  "Move to the start of the first line that is exactly LINE."
  (goto-char (point-min))
  (re-search-forward (concat "^" (regexp-quote line) "$"))
  (beginning-of-line))

(defun twincat-st-mode-test-line ()
  "Return the text of the current line."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(ert-deftest twincat-st-mode-test-imenu-lists-object-and-members ()
  "imenu lists the object, then each member, at its header line."
  (twincat-st-mode-test-with-fixture "FB_Editing.st"
    (let ((index (funcall imenu-create-index-function)))
      (should (equal (mapcar #'car index) '("FB_Editing" "Spin" "Count" "Reset")))
      (should (equal (mapcar (lambda (entry)
                               (save-excursion
                                 (goto-char (cdr entry))
                                 (twincat-st-mode-test-line)))
                             index)
                     '("FUNCTION_BLOCK FB_Editing EXTENDS FB_Base IMPLEMENTS I_Gadget"
                       "METHOD PUBLIC Spin : BOOL"
                       "PROPERTY PUBLIC Count : INT"
                       "METHOD Reset"))))))

(ert-deftest twincat-st-mode-test-imenu-of-a-dut ()
  "A DUT's imenu lists its type."
  (with-temp-buffer
    (insert "TYPE ST_A :\nSTRUCT\n\tn : INT;\nEND_STRUCT\nEND_TYPE\n")
    (twincat-st-mode)
    (should (equal (mapcar #'car (funcall imenu-create-index-function)) '("ST_A")))))

(ert-deftest twincat-st-mode-test-interface-view ()
  "An interface's view lists its members and re-indents unchanged."
  (twincat-st-mode-test-with-fixture "I_Lamp.view"
    (should (equal (mapcar #'car (funcall imenu-create-index-function))
                   '("I_Lamp" "Toggle" "Level" "Switch")))
    (let ((text (buffer-string)))
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) text)))))

(ert-deftest twincat-st-mode-test-which-function-names-the-member ()
  "`which-function' names the member at point, else the object."
  (require 'which-func)
  (twincat-st-mode-test-with-fixture "FB_Editing.st"
    (dolist (case '(("\tenable\t: BOOL;\t// run the sequence" . "FB_Editing")
                    ("{folder 'Api\\Commands'}" . "Spin")
                    ("\tstep := step + 1;" . "Spin")
                    ("END_METHOD" . "Spin")
                    ("Count := step;" . "Count")
                    ("step := Count;" . "Count")
                    ("(*@ body *)" . "Reset")
                    ("Reset();" . "FB_Editing")))
      (twincat-st-mode-test-goto (car case))
      (forward-char 1)
      (should (equal (cons (car case) (which-function)) case)))))

(ert-deftest twincat-st-mode-test-outline-headings ()
  "Outline headings: the object, each member from its first line, the body."
  (twincat-st-mode-test-with-fixture "FB_Editing.st"
    (let (headings)
      (while (progn (outline-next-heading) (not (eobp)))
        (push (cons (twincat-st-mode-test-line) (funcall outline-level)) headings))
      (should (equal (nreverse headings)
                     '(("{folder 'Api\\Commands'}" . 2)
                       ("PROPERTY PUBLIC Count : INT" . 2)
                       ("METHOD Reset" . 2)
                       ("CASE step OF" . 2))))
      (goto-char (point-min))
      (should (outline-on-heading-p))
      (should (= (funcall outline-level) 1)))))

(ert-deftest twincat-st-mode-test-outline-folds-a-member ()
  "Hiding a member's subtree hides its lines and nothing of its neighbours."
  (twincat-st-mode-test-with-fixture "FB_Editing.st"
    (outline-minor-mode 1)
    (twincat-st-mode-test-goto "{folder 'Api\\Commands'}")
    (outline-hide-subtree)
    (dolist (line '("METHOD PUBLIC Spin : BOOL" "\tstep := step + 1;" "Spin := TRUE;"))
      (twincat-st-mode-test-goto line)
      (should (equal (cons line (and (invisible-p (point)) t)) (cons line t))))
    (dolist (line '("{folder 'Api\\Commands'}" "PROPERTY PUBLIC Count : INT"
                    "\tenable\t: BOOL;\t// run the sequence"))
      (twincat-st-mode-test-goto line)
      (should (equal (cons line (and (invisible-p (point)) t)) (cons line nil))))))

(ert-deftest twincat-st-mode-test-no-faces-or-colours-defined ()
  "The package defines no face and names no colour; the theme styles it."
  (dolist (file (directory-files twincat-st-test-root t "\\`twincat-st.*\\.el\\'"))
    (let ((text (twincat-st-test-text file)))
      (dolist (forbidden '("(defface" ":foreground" ":background" ":color"
                           "set-face-" "custom-set-faces"))
        (should (equal (list file forbidden nil)
                       (list file forbidden (string-search forbidden text)))))
      (should (equal (list file nil)
                     (list file (string-match-p "\"#[[:xdigit:]]\\{3,12\\}\"" text)))))))

(ert-deftest twincat-st-mode-test-st-files-open-in-the-mode ()
  "A plain `.st' file opens in `twincat-st-mode', its text as written."
  (twincat-st-test-with-temp-copy file "FB_Editing.st"
    (let ((buffer (find-file-noselect file)))
      (unwind-protect
          (with-current-buffer buffer
            (should (eq major-mode 'twincat-st-mode))
            (should (equal (buffer-string)
                           (twincat-st-test-text
                            (twincat-st-test-fixture "FB_Editing.st"))))
            (should-not (buffer-modified-p)))
        (kill-buffer buffer)))))

(provide 'twincat-st-mode-test)
;;; twincat-st-mode-test.el ends here
