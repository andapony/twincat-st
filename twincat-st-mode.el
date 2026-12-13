;;; twincat-st-mode.el --- Editing Structured Text in twincat-st-mode  -*- lexical-binding: t; -*-

;;; Commentary:

;; The editing side of `twincat-st-mode' (defined in twincat-st.el):
;; the syntax table, highlighting, SMIE indentation, imenu, outline
;; folding and `which-function', for an ST view and for plain `.st'
;; files alike.  Nothing here knows about object files; the mode calls
;; `twincat-st--setup-editing' before it renders a view.
;;
;; Highlighting uses Emacs's standard faces only: the package defines
;; no faces and no colours, so the theme styles everything.

;;; Code:

(require 'cl-lib)
(require 'smie)

;;;; Syntax

(defvar twincat-st-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; Comment style a: (* *), nested as TwinCAT nests them.
    (modify-syntax-entry ?\( "()1n" table)
    (modify-syntax-entry ?\) ")(4n" table)
    (modify-syntax-entry ?* ". 23n" table)
    ;; Comment style c: // to the end of the line.
    (modify-syntax-entry ?/ ". 12c" table)
    (modify-syntax-entry ?\n "> c" table)
    ;; Strings: '...' and "...", with $ as ST's escape character.
    (modify-syntax-entry ?' "\"" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?$ "\\" table)
    (modify-syntax-entry ?\\ "." table)
    ;; Identifiers, and typed literals such as T#5S and 16#FF.
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?# "_" table)
    (dolist (char '(?+ ?- ?= ?< ?> ?& ?: ?. ?, ?^ ?% ?|))
      (modify-syntax-entry char "." table))
    table)
  "Syntax table of `twincat-st-mode'.")

;;;; Words

(defconst twincat-st--identifier "[[:alpha:]_][[:alnum:]_]*"
  "An ST identifier.")

(defconst twincat-st--object-keywords
  '("PROGRAM" "FUNCTION_BLOCK" "FUNCTION" "INTERFACE" "TYPE")
  "Keywords that open an object's declaration.")

(defconst twincat-st--member-keywords '("METHOD" "PROPERTY")
  "Keywords that open a member's declaration.")

(defconst twincat-st--modifiers
  '("PUBLIC" "PRIVATE" "PROTECTED" "INTERNAL" "ABSTRACT" "FINAL")
  "Modifiers between a header keyword and the name it defines.")

(defconst twincat-st--keywords
  (append twincat-st--object-keywords twincat-st--member-keywords
          twincat-st--modifiers
          '("ACTION" "STRUCT" "UNION" "EXTENDS" "IMPLEMENTS"
            "VAR" "VAR_INPUT" "VAR_OUTPUT" "VAR_IN_OUT" "VAR_GLOBAL"
            "VAR_TEMP" "VAR_STAT" "VAR_INST" "VAR_EXTERNAL" "VAR_CONFIG"
            "CONSTANT" "RETAIN" "PERSISTENT" "AT"
            "IF" "THEN" "ELSIF" "ELSE" "CASE" "OF" "FOR" "TO" "BY" "DO"
            "WHILE" "REPEAT" "UNTIL" "EXIT" "CONTINUE" "RETURN" "JMP"
            "GET" "SET"))
  "Structure, modifier and control-flow keywords.
Every END_ word is a keyword too.")

(defconst twincat-st--word-operators
  '("AND" "OR" "XOR" "NOT" "MOD" "AND_THEN" "OR_ELSE")
  "Operators written as words.")

(defconst twincat-st--elementary-types
  '("BOOL" "BIT" "BYTE" "WORD" "DWORD" "LWORD"
    "SINT" "USINT" "INT" "UINT" "DINT" "UDINT" "LINT" "ULINT"
    "REAL" "LREAL" "STRING" "WSTRING"
    "TIME" "LTIME" "DATE" "LDATE" "TIME_OF_DAY" "TOD" "LTOD"
    "DATE_AND_TIME" "DT" "LDT"
    "ANY" "ANY_BIT" "ANY_DATE" "ANY_DERIVED" "ANY_ELEMENTARY" "ANY_INT"
    "ANY_MAGNITUDE" "ANY_NUM" "ANY_REAL" "ANY_STRING"
    "PVOID" "XINT" "UXINT" "XWORD" "__XINT" "__UXINT" "__XWORD")
  "Elementary types.")

(defconst twincat-st--builtins
  '("THIS" "SUPER" "__ISVALIDREF" "__NEW" "__DELETE" "ADR" "SIZEOF")
  "Built-ins, besides the operator REF=.")

(defun twincat-st--header-regexp (keywords)
  "Return a regexp for a header line opening one of KEYWORDS.
Group 1 is the keyword, group 2 the name the line defines.  Modifiers
may come between them; the line may be indented."
  (concat "^[ \t]*\\_<\\(" (regexp-opt keywords) "\\)\\_>"
          "\\(?:[ \t]+" (regexp-opt twincat-st--modifiers) "\\_>\\)*"
          "[ \t]+\\(" twincat-st--identifier "\\)"))

;;;; The view's own lines

;; The writer (twincat-st.el) and highlighting share these.  The writer
;; is strict: a generated line stands at column 0, in capitals, written
;; as the view writes it, and any other line is code.

(defconst twincat-st--generated-lines
  '("END_METHOD" "END_PROPERTY" "GET" "END_GET" "SET" "END_SET"
    "END_FUNCTION_BLOCK" "END_PROGRAM" "END_FUNCTION" "END_INTERFACE")
  "The lines the view generates besides `{folder}' lines and the body marker.")

(defconst twincat-st--body-marker "(*@ body *)"
  "The line separating a declaration and a body where the split rule fails.")

(defconst twincat-st--body-marker-regexp
  (concat "^" (regexp-quote twincat-st--body-marker) "[ \t]*$")
  "The body marker line, as the writer takes it.")

(defconst twincat-st--reserved-line-regexp
  (concat "^[ \t]*\\(?:" (regexp-opt twincat-st--generated-lines)
          "\\|{folder[ \t]+'[^'\n]*'[ \t]*}\\)[ \t]*$")
  "A line the ST view generates, as highlighting finds it.
Deliberately more lenient than the writer: it is also matched indented,
in any case (font-lock folds case), and a `{folder}' line with any
spacing, so that a near miss still shows as the view's own line.")

(defun twincat-st--words (words)
  "Return a regexp matching any of WORDS as a whole symbol."
  (concat "\\_<" (regexp-opt words t) "\\_>"))

(defun twincat-st--code-p (pos)
  "Return non-nil if POS is outside comments and strings."
  (not (nth 8 (save-excursion (syntax-ppss pos)))))

(defun twincat-st--in-declaration-p (pos)
  "Return non-nil if POS is inside a VAR, STRUCT or UNION block.
That is, the nearest such keyword before POS in code opens a block
rather than ends one."
  (save-excursion
    (goto-char pos)
    (let ((case-fold-search t)
          found)
      (while (and (not found)
                  (re-search-backward
                   "\\_<\\(?:END_\\)?\\(?:VAR\\(?:_[[:alpha:]_]+\\)?\\|STRUCT\\|UNION\\)\\_>"
                   nil t))
        (when (twincat-st--code-p (point))
          (setq found (if (looking-at-p "END_") 'end 'open))))
      (eq found 'open))))

(defun twincat-st--header-line-p (pos)
  "Return non-nil if POS is on a FUNCTION, METHOD or PROPERTY header line."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (let ((case-fold-search t))
      (looking-at-p "[ \t]*\\_<\\(?:FUNCTION\\|METHOD\\|PROPERTY\\)\\_>"))))

(defun twincat-st--matcher (regexp &optional predicate resume)
  "Return a font-lock matcher for REGEXP in code.
A match counts only if it starts outside comments and strings and,
when PREDICATE is given, PREDICATE returns non-nil with point at its
start.  If RESUME is a group number, the next search starts at that
group's end, so that overlapping candidates (a list of names, nested
calls) are all found."
  (lambda (limit)
    (let ((case-fold-search t)
          found)
      (while (and (not found) (re-search-forward regexp limit t))
        (let ((start (match-beginning 0))
              (data (match-data)))
          (when (and (twincat-st--code-p start)
                     (or (null predicate)
                         (save-excursion (goto-char start) (funcall predicate))))
            (set-match-data data)
            (setq found t)
            (when resume
              (goto-char (match-end resume))))))
      found)))

;;;; Highlighting

(defconst twincat-st--type-prefix
  (concat "\\(?:\\(?:POINTER\\|REFERENCE\\)[ \t]+TO[ \t]+"
          "\\|ARRAY[ \t]*\\[[^]\n]*\\][ \t]*OF[ \t]+\\)*")
  "What may come between a colon and the type it declares.")

(defun twincat-st--font-lock-keywords (level)
  "Return the font-lock keywords of decoration LEVEL (1 to 3)."
  (let* ((id twincat-st--identifier)
         (keywords
         `(;; Level 1: keywords and word operators.
           ;; Level 2 before keywords, so OF and TO in types are types.
           (2 (,(twincat-st--matcher
                 "\\_<\\(?:ARRAY\\_>[ \t]*\\[[^]\n]*\\][ \t]*\\(OF\\)\\|\\(POINTER\\|REFERENCE\\)[ \t]+\\(TO\\)\\)\\_>")
               (1 'font-lock-type-face nil t)
               (2 'font-lock-type-face nil t)
               (3 'font-lock-type-face nil t)))
           (2 (,(twincat-st--matcher "\\_<ARRAY\\_>") (0 'font-lock-type-face)))
           (1 (,(twincat-st--matcher
                 (concat "\\_<\\(?:" (regexp-opt twincat-st--keywords)
                         "\\|END_[[:alpha:]_]+\\)\\_>"))
               (0 'font-lock-keyword-face)))
           (1 (,(twincat-st--matcher (twincat-st--words twincat-st--word-operators))
               (0 'font-lock-operator-face)))
           ;; Level 2: types, constants, numbers, pragmas.
           (2 (,(twincat-st--matcher (twincat-st--words twincat-st--elementary-types))
               (0 'font-lock-type-face)))
           (2 (,(twincat-st--matcher
                 (concat ":[ \t]*" twincat-st--type-prefix
                         "\\(" id "\\(?:\\." id "\\)*\\)")
                 (lambda () (or (twincat-st--in-declaration-p (point))
                                (twincat-st--header-line-p (point)))))
               (1 'font-lock-type-face)))
           (2 (,(twincat-st--matcher
                 (concat "\\_<\\(?:EXTENDS\\|IMPLEMENTS\\|,\\)[ \t]*\\("
                         id "\\(?:\\." id "\\)*\\)")
                 (lambda ()
                   (or (looking-at-p "\\(?:EXTENDS\\|IMPLEMENTS\\)\\_>")
                       (looking-back "\\_<\\(?:EXTENDS\\|IMPLEMENTS\\)\\_>[^;:\n]*"
                                     (line-beginning-position))))
                 1)
               (1 'font-lock-type-face)))
           (2 (,(twincat-st--matcher (twincat-st--words '("TRUE" "FALSE")))
               (0 'font-lock-constant-face)))
           (2 (,(twincat-st--matcher
                 "\\_<[[:alnum:]_]+#[-+]?[[:alnum:]_.:]*\\(?:-[[:digit:]][[:alnum:]_.:]*\\)*")
               (0 'font-lock-constant-face)))
           (2 (,(twincat-st--matcher
                 "\\_<[[:digit:]][[:digit:]_]*\\(?:\\.[[:digit:]_]+\\)?\\(?:e[-+]?[[:digit:]]+\\)?\\_>")
               (0 'font-lock-number-face)))
           (2 (,(twincat-st--matcher "{[^}\n]*}")
               (0 'font-lock-preprocessor-face t)))
           ;; Level 3: defined names, declared variables, built-ins, calls.
           (3 (,(twincat-st--matcher
                 (twincat-st--header-regexp (append twincat-st--object-keywords
                                                    twincat-st--member-keywords
                                                    '("ACTION"))))
               (2 'font-lock-function-name-face)))
           (3 (,(twincat-st--matcher
                 (concat "\\_<\\(" id "\\)\\(?:[ \t]*,[ \t]*" id "\\)*"
                         "[ \t]*\\(?:AT[ \t]+%[^:\n]*\\)?:\\(?:[^=]\\|$\\)")
                 (lambda ()
                   (and (twincat-st--in-declaration-p (point))
                        (progn (skip-chars-backward " \t")
                               (or (bolp) (memq (char-before) '(?, ?}))))))
                 1)
               (1 'font-lock-variable-name-face)))
           (3 (,(twincat-st--matcher (twincat-st--words twincat-st--builtins))
               (0 'font-lock-builtin-face)))
           (3 (,(twincat-st--matcher "\\_<REF=") (0 'font-lock-builtin-face)))
           (3 (,(twincat-st--matcher
                 (concat "\\_<\\(" id "\\)[ \t]*(\\(?:[^*]\\|$\\)")
                 nil 1)
               (1 'font-lock-function-call-face)))
           ;; Last, at every level: the view's own lines, over anything.
           (1 (,(twincat-st--matcher twincat-st--reserved-line-regexp)
               (0 'shadow t)))
           (1 (,(twincat-st--matcher twincat-st--body-marker-regexp)
               (0 'font-lock-comment-delimiter-face t))))))
    (delq nil (mapcar (lambda (k) (and (<= (car k) level) (cadr k))) keywords))))

(defvar twincat-st-font-lock-keywords-1 (twincat-st--font-lock-keywords 1)
  "Highlighting of keywords, comments and strings, and the view's lines.")

(defvar twincat-st-font-lock-keywords-2 (twincat-st--font-lock-keywords 2)
  "Level 1, plus types, constants, numbers and pragmas.")

(defvar twincat-st-font-lock-keywords-3 (twincat-st--font-lock-keywords 3)
  "Level 2, plus defined names, declared variables, built-ins and calls.")

;;;; Indentation

;; SMIE, with three local twists.  A header line (`METHOD PUBLIC Spin :
;; BOOL'), a VAR line (`VAR_INPUT CONSTANT') and an accessor line
;; (`GET') is one token from its keyword to the end of its code, so
;; what follows it is plainly its first line.  A case label's colon is
;; a separator like `;', and the lines directly inside a CASE are
;; placed by `twincat-st--indent-case'.  A line continuing a statement
;; goes one level in from the statement's start
;; (`twincat-st--indent-continuation').

(defconst twincat-st--header-tokens
  '("PROGRAM" "FUNCTION_BLOCK" "FUNCTION" "INTERFACE" "TYPE" "ACTION"
    "METHOD" "PROPERTY" "GET" "SET")
  "Tokens for header lines, whose contents start at the same column.")

(defconst twincat-st--smie-grammar
  (smie-prec2->grammar
   (smie-bnf->prec2
    '((id)
      (insts (insts ";" insts) (inst))
      (inst (id)
            ("IF" exp "THEN" insts "END_IF")
            ("IF" exp "THEN" insts "ELSE" insts "END_IF")
            ("IF" exp "THEN" insts "ELSIF" exp "THEN" insts "ELSE" insts "END_IF")
            ("IF" exp "THEN" insts "ELSIF" exp "THEN" insts
             "ELSIF" exp "THEN" insts "ELSE" insts "END_IF")
            ("CASE" exp "OF" insts "END_CASE")
            ("CASE" exp "OF" insts "ELSE" insts "END_CASE")
            ("FOR" exp "DO" insts "END_FOR")
            ("WHILE" exp "DO" insts "END_WHILE")
            ("REPEAT" insts "UNTIL" insts "END_REPEAT")
            ("VAR" insts "END_VAR")
            ("STRUCT" insts "END_STRUCT")
            ("UNION" insts "END_UNION")
            ("PROGRAM" insts "END_PROGRAM")
            ("FUNCTION_BLOCK" insts "END_FUNCTION_BLOCK")
            ("FUNCTION" insts "END_FUNCTION")
            ("INTERFACE" insts "END_INTERFACE")
            ("TYPE" insts "END_TYPE")
            ("ACTION" insts "END_ACTION")
            ("METHOD" insts "END_METHOD")
            ("PROPERTY" insts "END_PROPERTY")
            ("GET" insts "END_GET")
            ("SET" insts "END_SET"))
      (exp (id)))
    '((assoc ";"))))
  "SMIE grammar of Structured Text, as far as indentation needs it.")

(defconst twincat-st--smie-words
  (delete-dups
   (cl-loop for (token . _) in twincat-st--smie-grammar
            when (and (stringp token) (string-match-p "\\`[A-Z_]+\\'" token))
            collect token))
  "The grammar's keyword tokens.")

(defconst twincat-st--line-token-regexp
  (concat "[ \t]*\\(?:"
          (twincat-st--words (remove "GET" (remove "SET" twincat-st--header-tokens)))
          "\\|\\(VAR\\(?:_[[:alpha:]_]+\\)?\\)\\_>"
          "\\|\\(GET\\|SET\\)\\_>\\)")
  "The start of a line that is one token: header, VAR or accessor.")

(defun twincat-st--line-token ()
  "Return (TOKEN START END) if the current line is one token, else nil."
  (save-excursion
    (beginning-of-line)
    (let ((case-fold-search t))
      (when (looking-at twincat-st--line-token-regexp)
        (let* ((group (cond ((match-beginning 1) 1) ((match-beginning 2) 2) (t 3)))
               (start (match-beginning group))
               (word (match-end group))
               (end (progn (end-of-line)
                           ;; Back out of a // comment, then over others.
                           (let ((ppss (syntax-ppss)))
                             (when (nth 4 ppss) (goto-char (nth 8 ppss))))
                           (forward-comment (- (point)))
                           (max (point) word))))
          (and (twincat-st--code-p start)
               ;; An accessor is a line of its own.
               (or (/= group 3) (= end word))
               (list (if (= group 2) "VAR" (upcase (match-string-no-properties group)))
                     start end)))))))

(defun twincat-st--colon-token (pos)
  "Return the token for the colon at POS.
In a VAR block it is a plain colon; in code it ends a case label,
and so separates like `;'."
  (if (twincat-st--in-declaration-p pos) ":" ";"))

(defun twincat-st--word-token (word start)
  "Return the token for WORD, which starts at START."
  (let ((up (upcase word)))
    (cond
     ((not (member up twincat-st--smie-words)) word)
     ((member up twincat-st--header-tokens) (downcase word)) ; not a header line
     ((and (equal up "OF")
           (save-excursion
             (goto-char start)
             (forward-comment (- (point)))
             (eq (char-before) ?\])))
      "of-type")
     (t up))))

(defun twincat-st--smie-forward-token ()
  "Move over the next token and return it, for SMIE."
  (forward-comment (point-max))
  (let ((line (twincat-st--line-token))
        (start (point)))
    (cond
     ((and line (= start (nth 1 line)))
      (goto-char (nth 2 line))
      (car line))
     ((looking-at ":=") (goto-char (match-end 0)) ":=")
     ((eq (char-after) ?:) (forward-char 1) (twincat-st--colon-token start))
     ((eq (char-after) ?\;) (forward-char 1) ";")
     (t (twincat-st--word-token (smie-default-forward-token) start)))))

(defun twincat-st--smie-backward-token ()
  "Move back over the previous token and return it, for SMIE."
  (forward-comment (- (point)))
  (let ((line (twincat-st--line-token)))
    (cond
     ((and line (= (point) (nth 2 line)))
      (goto-char (nth 1 line))
      (car line))
     ((and (eq (char-before) ?=) (eq (char-before (1- (point))) ?:))
      (backward-char 2) ":=")
     ((eq (char-before) ?:) (backward-char 1) (twincat-st--colon-token (point)))
     ((eq (char-before) ?\;) (backward-char 1) ";")
     (t (let ((token (smie-default-backward-token)))
          (twincat-st--word-token token (point)))))))

(defun twincat-st--smie-rules (kind token)
  "SMIE indentation rules: KIND and TOKEN as `smie-rules-function' says."
  (pcase (cons kind token)
    ('(:elem . basic) tab-width)
    ('(:elem . args) 0)
    (`(:list-intro . ,_) t)
    (`(:after . ,(pred (lambda (token) (member token twincat-st--header-tokens))))
     0)))

(defun twincat-st--at-line-start-p ()
  "Return non-nil if only indentation precedes point on its line."
  (save-excursion (skip-chars-backward " \t") (bolp)))

(defun twincat-st--statement-start ()
  "Return where the statement continued at point starts.
Return nil if point starts a statement of its own.  A statement
starts after `;', a label's colon, a pragma or a keyword that opens a
block; one that opens with IF, CASE, FOR, WHILE, ELSIF or UNTIL
starts at that keyword."
  (save-excursion
    (let (last)
      (catch 'done
        (while t
          (forward-comment (- (point)))
          (cond
           ((bobp) (throw 'done last))
           ((eq (char-before) ?})       ; a pragma
            (throw 'done last))
           ((memq (syntax-class (syntax-after (1- (point)))) '(5 7)) ; ) or '
            (backward-sexp)
            (setq last (point)))
           ((eq (syntax-class (syntax-after (1- (point)))) 4) ; open paren
            (backward-char)
            (setq last (point)))
           (t
            (let* ((before (point))
                   (token (twincat-st--smie-backward-token)))
              (cond
               ((member token '("IF" "ELSIF" "CASE" "FOR" "WHILE" "UNTIL"))
                (throw 'done (point)))
               ((or (equal token ";")
                    (member token twincat-st--smie-words))
                (throw 'done last))
               ((= (point) before)
                (backward-char))
               (t (setq last (point))))))))))))

(defun twincat-st--keyword-at-point-p ()
  "Return non-nil if a grammar keyword or a closing paren is at point."
  (or (looking-at-p "\\s)")
      (save-excursion
        (member (twincat-st--smie-forward-token) twincat-st--smie-words))))

(defun twincat-st--indent-continuation ()
  "Indent a line that continues a statement one level past its start.
For `smie-indent-functions'."
  (when (and (twincat-st--at-line-start-p)
             (not (twincat-st--keyword-at-point-p)))
    (let ((start (twincat-st--statement-start)))
      (when start
        (save-excursion
          (goto-char start)
          (+ (current-indentation) tab-width))))))

(defconst twincat-st--case-label-regexp
  "[-+[:alnum:]_.#, \t]+:\\(?:[^=]\\|$\\)"
  "A case label at point: values, then a colon.")

(defun twincat-st--enclosing-case (token-pos token)
  "Return the position of the CASE whose branch TOKEN at TOKEN-POS opens.
TOKEN is the keyword a statement follows; return nil unless it is a
CASE's OF or ELSE."
  (when (member token '("OF" "ELSE"))
    (save-excursion
      (goto-char token-pos)
      (let ((parent (smie-backward-sexp token)))
        (and (equal (nth 2 parent) "CASE") (nth 1 parent))))))

(defun twincat-st--indent-case ()
  "Indent a statement line directly inside a CASE branch.
Labels go one level in from the CASE, the statements of a branch
two; ELSE stays at the CASE's column, its statements one level in.
For `smie-indent-functions'."
  (when (and (twincat-st--at-line-start-p)
             (not (twincat-st--statement-start))
             (or (not (twincat-st--keyword-at-point-p))
                 (let ((case-fold-search t))
                   (looking-at-p "\\(?:IF\\|CASE\\|FOR\\|WHILE\\|REPEAT\\)\\_>"))))
    (let* ((parent (save-excursion
                     (let ((parent (smie-backward-sexp ";")))
                       ;; Step back over the earlier statements and labels.
                       (while (equal (nth 2 parent) ";")
                         (goto-char (nth 1 parent))
                         (setq parent (smie-backward-sexp ";")))
                       parent)))
           (case-pos (and (nth 1 parent)
                          (twincat-st--enclosing-case (nth 1 parent) (nth 2 parent)))))
      (when case-pos
        (+ (save-excursion (goto-char case-pos) (current-indentation))
           (cond ((equal (nth 2 parent) "ELSE") tab-width)
                 ((looking-at-p twincat-st--case-label-regexp) tab-width)
                 (t (* 2 tab-width))))))))

;;;; Navigation: imenu, outline, which-function

;; All three are built on one scan of the buffer for its object and
;; members.  A member runs from the first of the pragma lines (its
;; `{folder ...}' line among them) right above its header to its END_
;; line.

(cl-defstruct (twincat-st--span (:constructor twincat-st--span))
  "The lines of the object, of a member, or of the object's body in a view."
  name level start header end)

(defconst twincat-st--header-name-regexp
  (twincat-st--header-regexp (append twincat-st--object-keywords
                                     twincat-st--member-keywords))
  "A header line: group 1 its keyword, group 2 the name it defines.")

(defvar-local twincat-st--spans-cache nil
  "(TICK . SPANS): the spans found at `buffer-chars-modified-tick' TICK.")

(defun twincat-st--first-line (header)
  "Return the start of the span whose header line starts at HEADER.
That is the first of the pragma lines right above it, if any."
  (save-excursion
    (goto-char header)
    (while (and (zerop (forward-line -1))
                (looking-at-p "[ \t]*{.*}[ \t]*$"))
      (setq header (point)))
    header))

(defun twincat-st--scan-spans ()
  "Return the spans of the buffer, in order: object, members, body."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search t)
            object members last-end)
        (while (re-search-forward twincat-st--header-name-regexp nil t)
          (let ((keyword (upcase (match-string-no-properties 1)))
                (name (match-string-no-properties 2))
                (header (line-beginning-position)))
            (when (twincat-st--code-p (match-beginning 1))
              (cond
               ((member keyword twincat-st--member-keywords)
                (let ((end (save-excursion
                             (if (re-search-forward
                                  (concat "^[ \t]*END_" keyword "\\_>") nil t)
                                 (line-end-position)
                               (point-max)))))
                  (push (twincat-st--span :name name :level 2
                                          :start (twincat-st--first-line header)
                                          :header header :end end)
                        members)
                  (setq last-end end)
                  (goto-char end)))
               ((not object)
                (setq object (twincat-st--span :name name :level 1
                                               :start (twincat-st--first-line header)
                                               :header header
                                               :end (point-max))))))))
        (let ((body
               (when (and object last-end)
                 (goto-char last-end)
                 (forward-line 1)
                 (skip-chars-forward " \t\n")
                 (unless (or (eobp) (looking-at-p twincat-st--reserved-line-regexp))
                   (twincat-st--span :level 2 :start (line-beginning-position)
                                     :header (line-beginning-position)
                                     :end (point-max))))))
          (delq nil (append (list object) (nreverse members) (list body))))))))

(defun twincat-st--spans ()
  "Return the spans of the buffer, scanning only after a change."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql (car twincat-st--spans-cache) tick)
      (setq twincat-st--spans-cache (cons tick (twincat-st--scan-spans))))
    (cdr twincat-st--spans-cache)))

(defun twincat-st-imenu-create-index ()
  "Return the imenu index: the object, then each member, by name."
  (cl-loop for span in (twincat-st--spans)
           when (twincat-st--span-name span)
           collect (cons (twincat-st--span-name span)
                         (twincat-st--span-header span))))

(defun twincat-st-current-member ()
  "Return the name of the member at point, else of the object, or nil."
  (let ((pos (point))
        found)
    (dolist (span (twincat-st--spans))
      (when (and (twincat-st--span-name span)
                 (<= (twincat-st--span-start span) pos)
                 (<= pos (twincat-st--span-end span)))
        (setq found (twincat-st--span-name span))))
    found))

(defun twincat-st--outline-search (&optional bound move backward looking-at)
  "Find an outline heading: the first line of a span.
For `outline-search-function', which see for BOUND, MOVE, BACKWARD
and LOOKING-AT."
  (let* ((starts (mapcar #'twincat-st--span-start (twincat-st--spans)))
         (start
          (cond
           (looking-at (car (memql (point) starts)))
           (backward (cl-find-if (lambda (start)
                                   (and (< start (point))
                                        (or (null bound) (>= start bound))))
                                 starts :from-end t))
           (t (cl-find-if (lambda (start)
                            (and (>= start (point))
                                 (or (null bound) (<= start bound))))
                          starts)))))
    (cond
     (start
      (goto-char start)
      (set-match-data (list start (line-end-position)))
      (unless (or looking-at backward)
        (goto-char (line-end-position)))
      t)
     (t
      (when (and move (not looking-at))
        (goto-char (or bound (if backward (point-min) (point-max)))))
      nil))))

(defun twincat-st--outline-level ()
  "Return the outline level of the heading at point: 1 the object, 2 else."
  (let ((span (cl-find (line-beginning-position) (twincat-st--spans)
                       :key #'twincat-st--span-start)))
    (if span (twincat-st--span-level span) 1)))

;;;; Setup

(defun twincat-st--setup-editing ()
  "Set up the current buffer for editing Structured Text."
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "\\(?:(\\*+\\|//+\\)[ \t]*")
  (setq-local comment-end-skip "[ \t]*\\(?:\\*+)\\|\n\\)")
  (setq-local parse-sexp-ignore-comments t)
  (setq-local indent-tabs-mode t)
  (setq-local tab-width 4)
  (smie-setup twincat-st--smie-grammar #'twincat-st--smie-rules
              :forward-token #'twincat-st--smie-forward-token
              :backward-token #'twincat-st--smie-backward-token)
  (setq-local smie-indent-functions
              (cl-loop for function in smie-indent-functions
                       when (eq function #'smie-indent-keyword)
                       append (list #'twincat-st--indent-case
                                    #'twincat-st--indent-continuation)
                       ;; Lines inside a comment stay as written,
                       ;; its closing line too.
                       unless (eq function #'smie-indent-comment-close)
                       collect function))
  (setq-local imenu-create-index-function #'twincat-st-imenu-create-index)
  (setq-local outline-search-function #'twincat-st--outline-search)
  (setq-local outline-level #'twincat-st--outline-level)
  (setq-local add-log-current-defun-function #'twincat-st-current-member)
  (twincat-st--member-indent-restore)
  (add-hook 'which-func-functions #'twincat-st-current-member nil t)
  (setq-local font-lock-defaults
              '((twincat-st-font-lock-keywords-1
                 twincat-st-font-lock-keywords-1
                 twincat-st-font-lock-keywords-2
                 twincat-st-font-lock-keywords-3)
                nil t)))

;;;; Member contents indented on screen

;; The view's text keeps every member's contents at column 0, as the
;; object file holds them.  This mode only shows them indented: each
;; line gets a `line-prefix' of one tab inside a METHOD or PROPERTY and
;; two inside a GET or SET.  The text, the writer and indentation are
;; untouched.
;;
;; Each line carries its `twincat-st--line-state' as the
;; `twincat-st--member-indent' text property.  After a change, lines are
;; worked out again from the changed line on, and only until a line past
;; the change keeps its state: everything below it is unchanged too.

(cl-defstruct (twincat-st--line-state
               (:type list)
               (:constructor twincat-st--line-state (tabs inside string comment))
               (:copier nil)
               (:predicate nil))
  "How a line of the view shows, and what it leaves the line below.
TABS is the tabs it shows; INSIDE the tabs the line below shows unless
that is itself a member or accessor line; STRING and COMMENT the string
and comment (nested comments by depth) the line starts inside, as
`syntax-ppss' gives them.  A list, so states compare with `equal'."
  tabs inside string comment)

(defconst twincat-st--accessor-keywords '("GET" "SET")
  "The keywords opening a property's accessors in the view.")

(defun twincat-st--alone-line-regexp (words)
  "Return a regexp for a line holding one of WORDS alone.
Lenient like `twincat-st--reserved-line-regexp': indented, any case."
  (concat "^[ \t]*" (regexp-opt words) "[ \t]*$"))

(defun twincat-st--end-words (keywords)
  "Return the END_ words closing KEYWORDS."
  (mapcar (lambda (keyword) (concat "END_" keyword)) keywords))

(defconst twincat-st--member-open-regexp
  (twincat-st--header-regexp twincat-st--member-keywords)
  "A member's header line.")

(defconst twincat-st--member-close-regexp
  (twincat-st--alone-line-regexp
   (twincat-st--end-words twincat-st--member-keywords))
  "A member's closing line, `END_METHOD' or `END_PROPERTY'.")

(defconst twincat-st--accessor-open-regexp
  (twincat-st--alone-line-regexp twincat-st--accessor-keywords)
  "An accessor's opening line, `GET' or `SET'.")

(defconst twincat-st--accessor-close-regexp
  (twincat-st--alone-line-regexp
   (twincat-st--end-words twincat-st--accessor-keywords))
  "An accessor's closing line, `END_GET' or `END_SET'.")

(defconst twincat-st--member-indent-properties
  '(line-prefix wrap-prefix twincat-st--member-indent)
  "The text properties this mode puts on the buffer.")

(defun twincat-st--line-state-at (inside)
  "Return the state of the line at point, the line above leaving INSIDE."
  (let* ((case-fold-search t)
         (ppss (syntax-ppss))
         (shows (lambda (tabs below)
                  (twincat-st--line-state tabs below (nth 3 ppss) (nth 4 ppss)))))
    (cond
     ((nth 8 ppss) (funcall shows inside inside))
     ((looking-at-p twincat-st--member-open-regexp) (funcall shows 0 1))
     ((looking-at-p twincat-st--member-close-regexp) (funcall shows 0 0))
     ((and (> inside 0) (looking-at-p twincat-st--accessor-open-regexp))
      (funcall shows 1 2))
     ((and (> inside 0) (looking-at-p twincat-st--accessor-close-regexp))
      (funcall shows 1 1))
     (t (funcall shows inside inside)))))

(defun twincat-st--inside-above ()
  "Return the tabs the line above point's leaves its line below, or 0."
  (let ((above (and (not (bobp))
                    (get-text-property (1- (line-beginning-position))
                                       'twincat-st--member-indent))))
    (if above (twincat-st--line-state-inside above) 0)))

(defun twincat-st--member-indent-update (beg end &rest _)
  "Show again the member indentation of the lines from BEG's on.
Through END at least, then until a line keeps its state.  For
`after-change-functions' too."
  (save-excursion
    (save-restriction
      (widen)
      (with-silent-modifications
        (goto-char beg)
        (beginning-of-line)
        (let ((inside (twincat-st--inside-above))
              (done nil))
          (while (not (or done (eobp)))
            (let ((state (twincat-st--line-state-at inside))
                  (line-end (min (point-max) (1+ (line-end-position)))))
              (if (and (> (point) end)
                       (equal state (get-text-property
                                     (point) 'twincat-st--member-indent)))
                  (setq done t)
                (let* ((tabs (twincat-st--line-state-tabs state))
                       (prefix (and (> tabs 0) (make-string tabs ?\t))))
                  (add-text-properties
                   (point) line-end
                   (list 'line-prefix prefix 'wrap-prefix prefix
                         'twincat-st--member-indent state)))
                (setq inside (twincat-st--line-state-inside state))
                (forward-line 1)))))))))

(defun twincat-st--member-indent-strip (text)
  "Return TEXT, a copy from the buffer, without this mode's properties."
  (when (stringp text)
    (remove-list-of-text-properties 0 (length text)
                                    twincat-st--member-indent-properties text))
  text)

(defvar-local twincat-st--member-indent-wanted nil
  "Non-nil if `twincat-st-member-indent-mode' was on in this buffer.
Permanent, so that a revert or recovery, which runs `twincat-st-mode'
again and so clears the mode, can turn it back on.")
(put 'twincat-st--member-indent-wanted 'permanent-local t)

;;;###autoload
(define-minor-mode twincat-st-member-indent-mode
  "Show the contents of each member indented, on screen only.
Lines inside a METHOD or PROPERTY show one tab in, lines inside a GET
or SET two.  The buffer's text is not changed: what is saved, copied
and indented is still the text at column 0.  It stays on through a
revert or recovery.  To have it in every view, add it to
`twincat-st-mode-hook'."
  :lighter nil
  (with-silent-modifications
    (remove-list-of-text-properties (point-min) (point-max)
                                    twincat-st--member-indent-properties))
  (setq twincat-st--member-indent-wanted twincat-st-member-indent-mode)
  (if twincat-st-member-indent-mode
      (progn
        (add-hook 'after-change-functions
                  #'twincat-st--member-indent-update nil t)
        (add-function :filter-return (local 'filter-buffer-substring-function)
                      #'twincat-st--member-indent-strip)
        (twincat-st--member-indent-update (point-min) (point-max)))
    (remove-hook 'after-change-functions
                 #'twincat-st--member-indent-update t)
    (remove-function (local 'filter-buffer-substring-function)
                     #'twincat-st--member-indent-strip)))

(defun twincat-st--member-indent-restore ()
  "Clear prefixes left from before the mode ran; turn it on if wanted.
For `twincat-st-mode' starting, afresh or again on a revert."
  (with-silent-modifications
    (remove-list-of-text-properties (point-min) (point-max)
                                    twincat-st--member-indent-properties))
  (when twincat-st--member-indent-wanted
    (twincat-st-member-indent-mode 1)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.st\\'" . twincat-st-mode))

(provide 'twincat-st-mode)
;;; twincat-st-mode.el ends here
