;;; twincat-st.el --- Edit TwinCAT 3 PLC objects as plain Structured Text  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "31.1"))
;; Keywords: languages
;; URL: https://github.com/andapony/twincat-st

;;; Commentary:

;; TwinCAT 3 stores each PLC object in an XML object file, its code in
;; CDATA sections.  This package shows an object file as its ST view
;; -- plain Structured Text, nothing of the XML left -- and maps an
;; edited view back onto the file, rewriting only the sections that
;; changed and copying every other byte.
;;
;; The core is two pure functions, on which everything else is built:
;;
;;   `twincat-st-view'   object file bytes -> ST view
;;   `twincat-st-write'  (view, original bytes) -> new bytes,
;;                       or signals `twincat-st-refused'
;;
;; The specification is https://github.com/andapony/twincat-st/issues/1.

;;; Code:

(require 'cl-lib)
(require 'twincat-st-mode)

;;;; Errors

(define-error 'twincat-st-error "TwinCAT object file error")

(define-error 'twincat-st-unreadable
  "Not an object file twincat-st can read" 'twincat-st-error)

(define-error 'twincat-st-unsupported
  "Object kind not supported yet" 'twincat-st-error)

;; Data: (MESSAGE POSITION), POSITION the 1-based character position
;; of the problem in the view (a buffer position when the view fills
;; a buffer).
(define-error 'twincat-st-refused
  "View can't be written back" 'twincat-st-error)

;;;; The object file, as the writer needs it

;; A section is one CDATA-holding element of the object file: a
;; `Declaration' or an `ST'.  KEY names it independently of the XML:
;; the `Name' attributes of the elements enclosing it below the object
;; element, then `declaration' or `body'.  The object's own sections
;; are (declaration) and (body).  BEG and END delimit the element's
;; content in the original bytes (its CDATA chunks); TEXT is that
;; content decoded, with LF line ends.
(cl-defstruct (twincat-st--section (:constructor twincat-st--section-create))
  key beg end text)

;; KIND is the object element: `dut', `gvl', `pou' or `itf'.  EOL is
;; the file's line ending, "\n" or "\r\n".  NAME is the object's
;; `Name'.  LINE-IDS lists the `LineIds' blocks as (NAME BEG . END),
;; BEG and END delimiting the block's lines in the original bytes,
;; indentation and line end included.
(cl-defstruct (twincat-st--object (:constructor twincat-st--object-create))
  kind eol sections name line-ids members)

;; A member is a named child element of the object element other than
;; its sections and `Folder's: KIND is `method', `property', or the
;; element's name downcased for kinds not known (`action', ...).
;; FOLDER is its `FolderPath' as the view shows it, `A\B' without the
;; trailing backslash, or nil at the top level.  Members are listed in
;; file order.
(cl-defstruct (twincat-st--member (:constructor twincat-st--member-create))
  kind name folder)

(defconst twincat-st--object-children
  '("Declaration" "Implementation" "Folder" "LineIds")
  "Children of the object element that are not members.")

(defconst twincat-st--object-kinds
  '(("DUT" . dut) ("GVL" . gvl) ("POU" . pou) ("Itf" . itf))
  "Object element names and the kinds they stand for.")

(defconst twincat-st--section-parts
  '(("Declaration" . declaration) ("ST" . body))
  "Elements whose content is a section, and the part each holds.")

(defun twincat-st--unreadable (format &rest args)
  "Signal `twincat-st-unreadable' with a message from FORMAT and ARGS."
  (signal 'twincat-st-unreadable (list (apply #'format format args))))

(defun twincat-st--decode (raw)
  "Return the text of CDATA content RAW: the chunks joined, decoded, LF."
  (let ((pos 0) chunks)
    (while (< pos (length raw))
      (let ((close (and (eq (string-search "<![CDATA[" raw pos) pos)
                        (string-search "]]>" raw pos))))
        (unless close
          (twincat-st--unreadable "Section content other than CDATA"))
        (push (substring raw (+ pos 9) close) chunks)
        (setq pos (+ close 3))))
    (string-replace "\r\n" "\n"
                    (decode-coding-string (apply #'concat (nreverse chunks))
                                          'utf-8-unix))))

(defun twincat-st--attribute (name attributes)
  "Return the value of attribute NAME in the start tag text ATTRIBUTES."
  (when (string-match (concat "\\_<" (regexp-quote name) "=\"\\([^\"]*\\)\"")
                      attributes)
    (match-string 1 attributes)))

(defun twincat-st--read-object (bytes)
  "Return the object file BYTES (a unibyte string) as a `twincat-st--object'."
  (when (multibyte-string-p bytes)
    (signal 'wrong-type-argument (list 'unibyte-string-p bytes)))
  (let ((case-fold-search nil)
        (pos 0) stack kind name sections line-ids members)
    ;; STACK holds (ELEMENT . NAME-ATTRIBUTE) for each open element.
    (while (string-match "<" bytes pos)
      (setq pos (match-beginning 0))
      (cond
       ((eq (string-match "<\\?\\|<!--" bytes pos) pos)
        (let ((close (if (equal (match-string 0 bytes) "<?") "?>" "-->")))
          (setq pos (+ (or (string-search close bytes pos)
                           (twincat-st--unreadable "Unclosed markup at byte %d" pos))
                       (length close)))))
       ((eq (string-match "</\\([[:alnum:]_]+\\)[ \t\r\n]*>" bytes pos) pos)
        (unless (equal (car (pop stack)) (match-string 1 bytes))
          (twincat-st--unreadable "Mismatched end tag at byte %d" pos))
        (setq pos (match-end 0)))
       ((eq (string-match "<\\([[:alnum:]_]+\\)\\([^>]*?\\)\\(/?\\)>" bytes pos)
            pos)
        (let ((element (match-string 1 bytes))
              (attributes (match-string 2 bytes))
              (empty (equal (match-string 3 bytes) "/"))
              (end (match-end 0)))
          (when (and (= (length stack) 1) (not kind))
            (setq kind (or (cdr (assoc element twincat-st--object-kinds))
                           (twincat-st--unreadable
                            "Unknown object element <%s>" element))
                  name (twincat-st--attribute "Name" attributes)))
          (when (and kind (= (length stack) 2)
                     (not (member element twincat-st--object-children)))
            (let ((folder (twincat-st--attribute "FolderPath" attributes)))
              (push (twincat-st--member-create
                     :kind (intern (downcase element))
                     :name (twincat-st--attribute "Name" attributes)
                     :folder (and folder (not (equal folder ""))
                                  (if (string-suffix-p "\\" folder)
                                      (substring folder 0 -1)
                                    folder)))
                    members)))
          (let ((part (cdr (assoc element twincat-st--section-parts))))
            (cond
             ((and part (not empty))
              (let ((close (concat "</" element ">")))
                (unless (string-search close bytes end)
                  (twincat-st--unreadable "Unclosed <%s>" element))
                (let ((content-end (string-search close bytes end)))
                  (push (twincat-st--section-create
                         :key (append (delq nil (mapcar #'cdr (reverse (butlast stack 2))))
                                      (list part))
                         :beg end :end content-end
                         :text (twincat-st--decode
                                (substring bytes end content-end)))
                        sections)
                  (setq end (+ content-end (length close))))))
             ((and (equal element "LineIds") (not empty))
              (let ((bol pos)
                    (close (or (string-search "</LineIds>" bytes end)
                               (twincat-st--unreadable "Unclosed <LineIds>"))))
                (while (and (> bol 0) (/= (aref bytes (1- bol)) ?\n))
                  (setq bol (1- bol)))
                (setq end (+ close (length "</LineIds>")))
                (push (cons (twincat-st--attribute "Name" attributes)
                            (cons bol (if (eq (string-match "\r?\n" bytes end) end)
                                          (match-end 0)
                                        end)))
                      line-ids)))
             ((not empty)
              (push (cons element (twincat-st--attribute "Name" attributes))
                    stack))))
          (setq pos end)))
       (t (twincat-st--unreadable "Unexpected markup at byte %d" pos))))
    (when stack
      (twincat-st--unreadable "Unclosed <%s>" (caar stack)))
    (unless kind
      (twincat-st--unreadable "No object element"))
    (twincat-st--object-create
     :kind kind
     :eol (if (string-search "\r\n" bytes) "\r\n" "\n")
     :sections (nreverse sections)
     :name name
     :line-ids (nreverse line-ids)
     :members (nreverse members))))

(defun twincat-st--object-text (object key)
  "Return the text of OBJECT's section KEY, or nil if it has none."
  (let ((section (cl-find key (twincat-st--object-sections object)
                          :key #'twincat-st--section-key :test #'equal)))
    (and section (twincat-st--section-text section))))

;;;; Text helpers

(defun twincat-st--norm (text)
  "Return TEXT without its trailing newlines: what the view keeps of it."
  (if (string-match "\n+\\'" text)
      (substring text 0 (match-beginning 0))
    text))

;;;; Object file -> ST view

(defun twincat-st--bodies-p (object)
  "Return non-nil if OBJECT and its members have bodies: if it is a POU.
An interface's members, and a DUT or GVL, are declarations alone."
  (eq (twincat-st--object-kind object) 'pou))

(defun twincat-st--accessors (object name)
  "Return the accessors of OBJECT's property NAME, \"Get\" or \"Set\".
They are listed in file order."
  (delete-dups
   (cl-loop for section in (twincat-st--object-sections object)
            for key = (twincat-st--section-key section)
            when (and (= (length key) 3) (equal (car key) name))
            collect (cadr key))))

(defun twincat-st--parts (object prefix)
  "Return the keys of a declaration and, if OBJECT has bodies, a body.
Each key starts with the list PREFIX."
  (cons (append prefix '(declaration))
        (and (twincat-st--bodies-p object) (list (append prefix '(body))))))

(defun twincat-st--expected-keys (object)
  "Return the keys of the sections OBJECT's view holds.
The object's own, then each member's: a method's declaration and
body, a property's declaration and each accessor's declaration and
body.  Bodies only if OBJECT has them."
  (append (if (memq (twincat-st--object-kind object) '(dut gvl))
              '((declaration))
            (twincat-st--parts object nil))
          (mapcan (lambda (member)
                    (let ((name (twincat-st--member-name member)))
                      (if (eq (twincat-st--member-kind member) 'property)
                          (cons (list name 'declaration)
                                (mapcan (lambda (accessor)
                                          (twincat-st--parts object (list name accessor)))
                                        (twincat-st--accessors object name)))
                        (twincat-st--parts object (list name)))))
                  (twincat-st--object-members object))))

(defun twincat-st--check-kind (object)
  "Signal `twincat-st-unsupported' unless OBJECT's kind is supported.
DUTs and GVLs are.  A POU or an interface is when its members are
methods and properties with accessors `Get' and `Set', and its
sections are those of such an object: a POU's each with a body."
  (let ((keys (mapcar #'twincat-st--section-key (twincat-st--object-sections object)))
        (expected (twincat-st--expected-keys object)))
    (unless (and (cl-every (lambda (member)
                             (memq (twincat-st--member-kind member) '(method property)))
                           (twincat-st--object-members object))
                 (cl-every (lambda (key)
                             (or (/= (length key) 3) (member (cadr key) '("Get" "Set"))))
                           keys)
                 (= (length keys) (length expected))
                 (cl-every (lambda (key) (member key keys)) expected))
      (signal 'twincat-st-unsupported (list (twincat-st--object-kind object))))))

(defun twincat-st--lines (text)
  "Return the lines of TEXT as the view shows them: none for empty TEXT.
TEXT nil, a section the object lacks, has none either."
  (let ((text (twincat-st--norm (or text ""))))
    (and (not (equal text "")) (split-string text "\n"))))

(defconst twincat-st--split-header-regexp
  (concat "\\`[ \t]*"
          (regexp-opt '("FUNCTION_BLOCK" "FUNCTION" "PROGRAM" "METHOD" "PROPERTY"
                        "INTERFACE" "TYPE" "VAR_GLOBAL"))
          "\\_>")
  "A line that starts a declaration.")

(defun twincat-st--split (lines)
  "Return how many of LINES the split rule gives the declaration.
The declaration runs through its last `END_VAR' (or `END_TYPE'), or
else through its first header line; with neither it is all of LINES."
  (let ((case-fold-search t) (i 0) last-end header)
    (dolist (line lines)
      (setq i (1+ i))
      (when (string-match-p "\\`[ \t]*END_\\(?:VAR\\|TYPE\\)\\_>" line)
        (setq last-end i))
      (when (and (not header)
                 (string-match-p twincat-st--split-header-regexp line))
        (setq header i)))
    (or last-end header (length lines))))

(defconst twincat-st--body-marker "(*@ body *)"
  "The line separating a declaration and a body where the split rule fails.")

(defun twincat-st--pair (declaration body)
  "Return the view lines of DECLARATION followed by BODY.
They are separated by `twincat-st--body-marker' where the split rule
would not find the boundary between them, and only there.  BODY nil,
for an interface's sections, gives DECLARATION's lines alone."
  (let ((dl (twincat-st--lines declaration))
        (bl (twincat-st--lines body)))
    (append dl
            (unless (or (null body)
                        (= (twincat-st--split (append dl bl)) (length dl)))
              (list twincat-st--body-marker))
            bl)))

(defconst twincat-st--closed-kinds
  '((pou "FUNCTION_BLOCK" "FUNCTION" "PROGRAM")
    (itf "INTERFACE"))
  "The kinds of object whose view ends in a closing line, and their headers.")

(defun twincat-st--closing-line (lines kind)
  "Return the line closing an object of KIND whose declaration is among LINES.
Return (CLOSING . INDEX), INDEX that of the header line naming the
object's kind, or nil when no line is such a header."
  (let ((case-fold-search t)
        (regexp (concat "\\`[ \t]*\\("
                        (regexp-opt (cdr (assq kind twincat-st--closed-kinds)))
                        "\\)\\_>"))
        (i 0) found)
    (while (and lines (not found))
      (when (string-match regexp (car lines))
        (setq found (cons (concat "END_" (upcase (match-string 1 (car lines))))
                          i)))
      (setq i (1+ i) lines (cdr lines)))
    found))

(defun twincat-st-view (bytes)
  "Return the ST view of the object file BYTES, a unibyte string.
The view is a string with LF line ends, ending in one newline.  A
DUT's or GVL's view is its declaration alone.  A POU's is its
declaration, its methods and properties in file order, its body and a
generated closing `END_...' line; an interface's the same without
bodies, closed by `END_INTERFACE'.  Signals `twincat-st-unreadable' if
BYTES is not an object file, and `twincat-st-unsupported' for a kind
not supported yet."
  (let* ((object (twincat-st--read-object bytes))
         (kind (twincat-st--object-kind object))
         (declaration (progn (twincat-st--check-kind object)
                             (or (twincat-st--object-text object '(declaration))
                                 ""))))
    (if (assq kind twincat-st--closed-kinds)
        (let ((closing (car (twincat-st--closing-line
                             (twincat-st--lines declaration) kind))))
          (unless closing
            (signal 'twincat-st-unsupported (list kind)))
          (concat (mapconcat #'identity
                             (append (twincat-st--object-lines object declaration)
                                     (list closing))
                             "\n")
                  "\n"))
      (concat (twincat-st--norm declaration) "\n"))))

(defun twincat-st--object-lines (object declaration)
  "Return the view lines of the POU or interface OBJECT.
DECLARATION is its declaration.  Without members, the declaration and
body are paired.  With members, each follows the declaration after a
blank line, in file order, and the body after another, unless it is
empty or OBJECT, an interface, has none."
  (let ((body (twincat-st--object-text object '(body)))
        (members (twincat-st--object-members object)))
    (if (null members)
        (twincat-st--pair declaration body)
      (append (twincat-st--lines declaration)
              (mapcan (lambda (member) (cons "" (twincat-st--member-lines object member)))
                      members)
              (let ((lines (twincat-st--lines body)))
                (and lines (cons "" lines)))))))

(defun twincat-st--folder-line (folder)
  "Return the view line putting a member in FOLDER, `A\\B'."
  (format "{folder '%s'}" folder))

(defun twincat-st--member-lines (object member)
  "Return the view lines of OBJECT's method or property MEMBER.
Its `{folder}' line if it has a folder.  A method's declaration and
body paired, and a generated `END_METHOD'.  A property's declaration,
then each accessor's as `GET' or `SET', its declaration and body
paired, and `END_GET' or `END_SET'; then a generated `END_PROPERTY'.
In an interface, the bodies are left out."
  (let* ((name (twincat-st--member-name member))
         (folder (twincat-st--member-folder member))
         (text (lambda (&rest key)
                 (twincat-st--object-text object (cons name key)))))
    (append (and folder (list (twincat-st--folder-line folder)))
            (if (eq (twincat-st--member-kind member) 'method)
                (append (twincat-st--pair (funcall text 'declaration)
                                          (funcall text 'body))
                        (list "END_METHOD"))
              (append (twincat-st--lines (funcall text 'declaration))
                      (mapcan (lambda (accessor)
                                (let ((word (upcase accessor)))
                                  (append (list word)
                                          (twincat-st--pair
                                           (funcall text accessor 'declaration)
                                           (funcall text accessor 'body))
                                          (list (concat "END_" word)))))
                              (twincat-st--accessors object name))
                      (list "END_PROPERTY"))))))

;;;; ST view -> sections

(defun twincat-st--refuse (view pos format &rest args)
  "Refuse VIEW at character offset POS, with a message from FORMAT and ARGS.
The message is prefixed with the line number of POS."
  (signal 'twincat-st-refused
          (list (format "Line %d: %s"
                        (1+ (cl-count ?\n view :end pos))
                        (apply #'format format args))
                (1+ pos))))

(defconst twincat-st--structure-line-regexp
  (concat "^\\(?:"
          (regexp-opt '("END_METHOD" "END_PROPERTY" "GET" "END_GET" "SET" "END_SET"
                        "END_FUNCTION_BLOCK" "END_PROGRAM" "END_FUNCTION"
                        "END_INTERFACE" "(*@ body *)"))
          "\\|{folder '[^\n]*'}"
          "\\|\\(?:METHOD\\|PROPERTY\\)\\_>[^\n]*"
          "\\)[ \t]*$")
  "A line the view generates, or one that starts a member.")

(defun twincat-st--view-lines (view)
  "Return VIEW's lines as a list of (OFFSET . TEXT), trailing blanks dropped.
OFFSET is the character offset of the line's start in VIEW."
  (let ((offset 0) lines)
    (dolist (line (split-string view "\n"))
      (push (cons offset line) lines)
      (setq offset (+ offset (length line) 1)))
    (while (and lines (string-match-p "\\`[ \t]*\\'" (cdar lines)))
      (pop lines))
    (nreverse lines)))

;; A member as the view holds it.  KIND is `method' or `property';
;; NAME the name its header line gives it; FOLDER the folder its
;; `{folder}' line names, or nil.  OFFSET and FOLDER-OFFSET are the
;; character offsets in the view of its header line and of its
;; `{folder}' line (nil without one).  SECTIONS is an alist of (KEY
;; . TEXT), KEY relative to the member: (declaration), (body),
;; ("Get" declaration), ...  ACCESSORS lists a property's accessors in
;; view order as (NAME . OFFSET), NAME "Get" or "Set", OFFSET that of
;; its `GET' or `SET' line.
(cl-defstruct (twincat-st--view-member (:constructor twincat-st--view-member-create))
  kind name folder offset folder-offset sections accessors)

(defconst twincat-st--member-name-regexp
  (concat "\\`\\(?:METHOD\\|PROPERTY\\)"
          "\\(?:[ \t]+\\(?:PUBLIC\\|PRIVATE\\|PROTECTED\\|INTERNAL\\|FINAL\\|ABSTRACT\\)\\_>\\)*"
          "[ \t]+\\([[:alpha:]_][[:alnum:]_]*\\)")
  "A member's header line; group 1 is the member's name.")

(defun twincat-st--line-role (text)
  "Return what the view line TEXT is to the view's structure.
`header' for a line starting a member, `folder' for a `{folder}' line,
`end-method' for `END_METHOD', `end-property' for `END_PROPERTY',
`accessor' for `GET' or `SET', `end-accessor' for `END_GET' or
`END_SET', `marker' for the body marker, `reserved' for any other line
the view generates, nil for code."
  (let ((case-fold-search nil))
    (cond ((string-match-p "\\`\\(?:METHOD\\|PROPERTY\\)\\_>" text) 'header)
          ((string-match-p "\\`{folder '[^\n]*'}[ \t]*\\'" text) 'folder)
          ((string-match-p "\\`END_METHOD[ \t]*\\'" text) 'end-method)
          ((string-match-p "\\`END_PROPERTY[ \t]*\\'" text) 'end-property)
          ((string-match-p "\\`\\(?:GET\\|SET\\)[ \t]*\\'" text) 'accessor)
          ((string-match-p "\\`END_\\(?:GET\\|SET\\)[ \t]*\\'" text) 'end-accessor)
          ((equal (string-trim-right text) twincat-st--body-marker) 'marker)
          ((string-match-p twincat-st--structure-line-regexp text) 'reserved))))

(defun twincat-st--blank-p (line)
  "Return non-nil if LINE, (OFFSET . TEXT), is blank."
  (string-match-p "\\`[ \t]*\\'" (cdr line)))

(defun twincat-st--join (lines)
  "Return the texts of LINES, each (OFFSET . TEXT), joined by newlines."
  (mapconcat #'cdr lines "\n"))

(defun twincat-st--refuse-line (view line)
  "Refuse VIEW at LINE, (OFFSET . TEXT), a generated line out of place."
  (let ((text (cdr line)))
    (pcase (twincat-st--line-role text)
      ((or 'end-method 'end-property 'end-accessor)
       (twincat-st--refuse view (car line) "`%s' closes no `%s'"
                           text (substring (string-trim-right text) 4)))
      ('folder
       (twincat-st--refuse view (car line)
                           "`%s' belongs directly above a member, above its pragmas" text))
      (_ (twincat-st--refuse view (car line) "`%s' is a line the view generates" text)))))

(defun twincat-st--check-code (view lines)
  "Refuse VIEW at the first of LINES, each (OFFSET . TEXT), that isn't code."
  (dolist (line lines)
    (when (twincat-st--line-role (cdr line))
      (twincat-st--refuse-line view line))))

(defun twincat-st--unpair (view lines bodies)
  "Return LINES, each (OFFSET . TEXT), as (DECLARATION . BODY) texts.
They split at the body marker if LINES hold one, else by the split
rule.  Refuses VIEW at a second marker or another generated line.
Unless BODIES, LINES are a declaration alone, BODY is nil and a
marker is refused too."
  (let ((i 0) marker)
    (dolist (line lines)
      (pcase (twincat-st--line-role (cdr line))
        ((or 'nil 'header))
        ((and 'marker (guard bodies))
         (when marker
           (twincat-st--refuse view (car line) "`%s' may appear only once"
                               twincat-st--body-marker))
         (setq marker i))
        (_ (twincat-st--refuse-line view line)))
      (setq i (1+ i)))
    (let* ((texts (mapcar #'cdr lines))
           (split (cond ((not bodies) (length texts))
                        (marker)
                        (t (twincat-st--split texts)))))
      (cons (mapconcat #'identity (take split texts) "\n")
            (and bodies
                 (mapconcat #'identity (nthcdr (if marker (1+ split) split) texts)
                            "\n"))))))

(defun twincat-st--own-sections (pair)
  "Return PAIR, (DECLARATION . BODY), as an alist of sections.
A nil BODY, in an interface, is no section."
  (cons (cons '(declaration) (car pair))
        (and (cdr pair) (list (cons '(body) (cdr pair))))))

(defun twincat-st--take-folder (prefix)
  "Return the lines PREFIX above a header as (FOLDER OFFSET . REST).
FOLDER is what PREFIX's first line, a `{folder}' line, names, and
OFFSET that line's; without one both are nil and REST is PREFIX."
  (if (and prefix (eq (twincat-st--line-role (cdar prefix)) 'folder))
      (let ((line (car prefix)))
        (string-match "\\`{folder '\\([^\n]*\\)'}" (cdr line))
        (cl-list* (match-string 1 (cdr line)) (car line) (cdr prefix)))
    (cons nil (cons nil prefix))))

(defun twincat-st--header-name (view header kind)
  "Return the name the member HEADER line of VIEW gives, or refuse VIEW.
KIND, \"method\" or \"property\", names what the line starts."
  (or (let ((case-fold-search t))
        (and (string-match twincat-st--member-name-regexp (cdr header))
             (match-string 1 (cdr header))))
      (twincat-st--refuse view (car header) "`%s' names no %s" (cdr header) kind)))

(defun twincat-st--parse-method (view prefix header inner bodies)
  "Return a method of VIEW as a `twincat-st--view-member'.
PREFIX are its lines above its HEADER line, its `{folder}' line and
pragmas; INNER those between HEADER and its `END_METHOD'.  Each line
is (OFFSET . TEXT).  Unless BODIES, the method has a declaration alone."
  (pcase-let ((`(,folder ,folder-offset . ,prefix) (twincat-st--take-folder prefix)))
    (let ((name (twincat-st--header-name view header "method")))
      (twincat-st--view-member-create
       :kind 'method :name name :folder folder
       :offset (car header) :folder-offset folder-offset
       :sections (twincat-st--own-sections
                  (twincat-st--unpair view (append prefix (list header) inner) bodies))))))

(defun twincat-st--parse-property (view prefix header inner bodies)
  "Return a property of VIEW as a `twincat-st--view-member'.
PREFIX are its lines above its HEADER line, its `{folder}' line and
pragmas; INNER those between HEADER and its `END_PROPERTY': the rest
of its declaration, then its accessors, each from its `GET' or `SET'
line to its `END_GET' or `END_SET'.  Each line is (OFFSET . TEXT).
Unless BODIES, accessors have a declaration alone."
  (pcase-let ((`(,folder ,folder-offset . ,prefix) (twincat-st--take-folder prefix)))
    (let* ((name (twincat-st--header-name view header "property"))
           (start (or (cl-position 'accessor inner
                                   :key (lambda (line) (twincat-st--line-role (cdr line))))
                      (length inner)))
           (rest (nthcdr start inner))
           (sections (list (cons '(declaration)
                                 (twincat-st--join (append prefix (list header)
                                                           (take start inner))))))
           accessors)
      (twincat-st--check-code view prefix)
      (twincat-st--check-code view (take start inner))
      (while rest
        (let ((line (pop rest)))
          (cond
           ((twincat-st--blank-p line))
           ((not (eq (twincat-st--line-role (cdr line)) 'accessor))
            (if (twincat-st--line-role (cdr line))
                (twincat-st--refuse-line view line)
              (twincat-st--refuse view (car line)
                                  "`%s' is outside `GET' and `SET' in property `%s'"
                                  (cdr line) name)))
           (t
            (let* ((word (string-trim-right (cdr line)))
                   (accessor (capitalize word))
                   (end (concat "END_" word))
                   lines close)
              (when (assoc accessor accessors)
                (twincat-st--refuse view (car line) "a second `%s' in property `%s'"
                                    word name))
              (while (and rest (not close))
                (let ((next (pop rest)))
                  (pcase (twincat-st--line-role (cdr next))
                    ('end-accessor
                     (if (equal (string-trim-right (cdr next)) end)
                         (setq close next)
                       (twincat-st--refuse-line view next)))
                    ('accessor (setq rest nil))
                    (_ (push next lines)))))
              (unless close
                (twincat-st--refuse view (car line) "`%s' has no `%s'" word end))
              (push (cons accessor (car line)) accessors)
              (dolist (section (twincat-st--own-sections
                                (twincat-st--unpair view (nreverse lines) bodies)))
                (push (cons (cons accessor (car section)) (cdr section)) sections)))))))
      (twincat-st--view-member-create
       :kind 'property :name name :folder folder
       :offset (car header) :folder-offset folder-offset
       :sections (nreverse sections) :accessors (nreverse accessors)))))

(defun twincat-st--parse-members (view lines bodies)
  "Return LINES of VIEW, from its first member on, as (MEMBERS . BODY).
MEMBERS are `twincat-st--view-member's in view order, BODY the lines
after the last member and the blank line that separates them.  Every
line is (OFFSET . TEXT).  A member's lines run from the blank line
after the previous member, if any, to its `END_METHOD' or
`END_PROPERTY'.  Unless BODIES, members have declarations alone."
  (let (members body)
    (while lines
      (let (prefix header inner end)
        (while (not (eq (twincat-st--line-role (cdar lines)) 'header))
          (push (pop lines) prefix))
        (setq header (pop lines))
        (let* ((property (string-prefix-p "PROPERTY" (cdr header)))
               (closer (if property 'end-property 'end-method)))
          (while (and lines (not end))
            (let* ((line (pop lines))
                   (role (twincat-st--line-role (cdr line))))
              (cond ((eq role closer) (setq end line))
                    ((eq role 'header) (setq lines nil))
                    (t (push line inner)))))
          (unless end
            (twincat-st--refuse view (car header) "`%s' has no `%s'" (cdr header)
                                (if property "END_PROPERTY" "END_METHOD")))
          (push (funcall (if property #'twincat-st--parse-property #'twincat-st--parse-method)
                         view (nreverse prefix) header (nreverse inner) bodies)
                members))
        (let (between)
          (while (and lines (not (eq (twincat-st--line-role (cdar lines)) 'header)))
            (push (pop lines) between))
          (setq between (nreverse between))
          (when (and between (twincat-st--blank-p (car between)))
            (pop between))
          (if lines
              (setq lines (append between lines))
            (setq body between)))))
    (cons (nreverse members) body)))

(defun twincat-st--parse-object (view object)
  "Return VIEW of the POU or interface OBJECT parsed.
The result is (SECTIONS MEMBERS CLOSING).  SECTIONS is an alist of
the object's own sections, (KEY . TEXT); MEMBERS the view's members,
`twincat-st--view-member's, in view order; CLOSING the offset of the
closing line.  Signals
`twincat-st-refused' when VIEW can't be mapped back."
  (let* ((kind (twincat-st--object-kind object))
         (bodies (twincat-st--bodies-p object))
         (lines (twincat-st--view-lines view))
         (closing (twincat-st--closing-line (mapcar #'cdr lines) kind))
         (last (car (last lines)))
         (case-fold-search nil))
    (unless closing
      (twincat-st--refuse view 0 "no %s header"
                          (if bodies "FUNCTION_BLOCK, PROGRAM or FUNCTION" "INTERFACE")))
    (unless (and (< (cdr closing) (1- (length lines)))
                 (string-match-p (concat "\\`" (car closing) "[ \t]*\\'") (cdr last)))
      (twincat-st--refuse view (if last (car last) 0)
                          "the view must end with `%s'" (car closing)))
    (setq lines (butlast lines))
    (let ((first (cl-position 'header lines
                              :key (lambda (line) (twincat-st--line-role (cdr line))))))
      (if (not first)
          (list (twincat-st--own-sections (twincat-st--unpair view lines bodies))
                nil (car last))
        ;; The first member starts at the pragmas and `{folder}' line
        ;; right above its header; the declaration ends before them.
        (while (and (> first 0) (string-prefix-p "{" (cdr (nth (1- first) lines))))
          (setq first (1- first)))
        (let ((head (take first lines))
              (parsed (twincat-st--parse-members view (nthcdr first lines) bodies)))
          (when (and head (twincat-st--blank-p (car (last head))))
            (setq head (butlast head)))
          (twincat-st--check-code view head)
          (twincat-st--check-code view (cdr parsed))
          (unless bodies
            (let ((stray (cl-find-if-not #'twincat-st--blank-p (cdr parsed))))
              (when stray
                (twincat-st--refuse view (car stray)
                                    "`%s' belongs to no member: an interface has no body"
                                    (cdr stray)))))
          (list (twincat-st--own-sections
                 (cons (twincat-st--join head)
                       (and bodies (twincat-st--join (cdr parsed)))))
                (car parsed) (car last)))))))

(defun twincat-st--check-accessors (view object member)
  "Refuse VIEW unless the property MEMBER has OBJECT's accessors, in order.
Adding, deleting and reordering accessors aren't supported yet."
  (let ((name (twincat-st--view-member-name member))
        (file (twincat-st--accessors object (twincat-st--view-member-name member)))
        (accessors (twincat-st--view-member-accessors member)))
    (dolist (accessor accessors)
      (unless (member (car accessor) file)
        (twincat-st--refuse view (cdr accessor)
                            "property `%s' has no `%s' in the file: adding accessors isn't supported yet"
                            name (upcase (car accessor)))))
    (dolist (accessor file)
      (unless (assoc accessor accessors)
        (twincat-st--refuse view (twincat-st--view-member-offset member)
                            "property `%s' lacks its `%s': deleting accessors isn't supported yet"
                            name (upcase accessor))))
    (cl-loop for accessor in accessors
             for expected in file
             unless (equal (car accessor) expected)
             do (twincat-st--refuse view (cdr accessor)
                                    "`%s' is out of the file's order in property `%s'"
                                    (upcase (car accessor)) name))))

(defun twincat-st--check-members (view object members closing)
  "Refuse VIEW unless its MEMBERS are OBJECT's, in order, kind and folder.
Adding, deleting, renaming, reordering and moving members aren't
supported yet, nor a property's accessors changing.  CLOSING is the
offset of VIEW's closing line, where a member missing after the last
is refused."
  (let* ((originals (twincat-st--object-members object))
         (names (mapcar #'twincat-st--member-name originals))
         (original (lambda (name)
                     (cl-find name originals :key #'twincat-st--member-name :test #'equal)))
         (kind-of (lambda (member)
                    (symbol-name (if (twincat-st--member-p member)
                                     (twincat-st--member-kind member)
                                   (twincat-st--view-member-kind member)))))
         seen)
    (dolist (member members)
      (let ((name (twincat-st--view-member-name member))
            (offset (twincat-st--view-member-offset member)))
        (cond
         ((member name seen)
          (twincat-st--refuse view offset "a second %s `%s'" (funcall kind-of member) name))
         ((not (funcall original name))
          (twincat-st--refuse view offset
                              "no %s `%s' in the file: adding or renaming members isn't supported yet"
                              (funcall kind-of member) name))
         ((not (eq (twincat-st--view-member-kind member)
                   (twincat-st--member-kind (funcall original name))))
          (twincat-st--refuse view offset "`%s' is a %s in the file, not a %s"
                              name (funcall kind-of (funcall original name))
                              (funcall kind-of member))))
        (push name seen)))
    (dolist (name names)
      (unless (member name seen)
        (let* ((later (cl-find-if (lambda (later) (member later seen))
                                  (cdr (member name names))))
               (next (and later (cl-find later members
                                         :key #'twincat-st--view-member-name
                                         :test #'equal))))
          (twincat-st--refuse view (if next (twincat-st--view-member-offset next) closing)
                              "%s `%s' is missing: deleting members isn't supported yet"
                              (funcall kind-of (funcall original name)) name))))
    (cl-loop for member in members
             for name in names
             unless (equal (twincat-st--view-member-name member) name)
             do (twincat-st--refuse view (twincat-st--view-member-offset member)
                                    "%s `%s' is out of the file's order: reordering members isn't supported yet"
                                    (funcall kind-of member)
                                    (twincat-st--view-member-name member)))
    (dolist (member members)
      (let ((name (twincat-st--view-member-name member)))
        (unless (equal (twincat-st--view-member-folder member)
                       (twincat-st--member-folder (funcall original name)))
          (twincat-st--refuse view (or (twincat-st--view-member-folder-offset member)
                                       (twincat-st--view-member-offset member))
                              "%s `%s' changes folder: moving members isn't supported yet"
                              (funcall kind-of member) name))
        (when (eq (twincat-st--view-member-kind member) 'property)
          (twincat-st--check-accessors view object member))))))

(defun twincat-st--parse-view (view object)
  "Return VIEW's sections for OBJECT as an alist of (KEY . TEXT).
Signals `twincat-st-refused' when VIEW can't be mapped onto OBJECT."
  (if (assq (twincat-st--object-kind object) twincat-st--closed-kinds)
      (pcase-let ((`(,sections ,members ,closing) (twincat-st--parse-object view object)))
        (twincat-st--check-members view object members closing)
        (append sections
                (mapcan (lambda (member)
                          (mapcar (lambda (section)
                                    (cons (cons (twincat-st--view-member-name member)
                                                (car section))
                                          (cdr section)))
                                  (twincat-st--view-member-sections member)))
                        members)))
    (twincat-st--parse-declaration-only view object)))

(defun twincat-st--parse-declaration-only (view object)
  "Return the DUT or GVL VIEW's sections for OBJECT as an alist.
Signals `twincat-st-refused' when VIEW holds a line it can't."
  (let ((case-fold-search nil))
    (when (string-match twincat-st--structure-line-regexp view)
      (twincat-st--refuse view (match-beginning 0)
                          "`%s' has no place in a %s, which holds a declaration alone"
                          (match-string 0 view)
                          (upcase (symbol-name (twincat-st--object-kind object))))))
  (list (cons '(declaration) view)))

;;;; Sections -> bytes

(defun twincat-st--cdata (text eol)
  "Return TEXT as the bytes of CDATA content in a file whose line end is EOL.
A `]]>' in TEXT is split across two CDATA chunks, as XAE does."
  (concat "<![CDATA["
          (encode-coding-string
           (string-replace "\n" eol (string-replace "]]>" "]]]]><![CDATA[>" text))
           'utf-8-unix)
          "]]>"))

(defun twincat-st--new-text (key text)
  "Return TEXT as written for a changed section KEY.
A declaration ends in one newline, a body in none."
  (if (eq (car (last key)) 'declaration)
      (concat (twincat-st--norm text) "\n")
    (twincat-st--norm text)))

(defun twincat-st-write (view bytes)
  "Return the object file BYTES rewritten from the ST VIEW.
BYTES is the original file as a unibyte string; the result is one
too.  A section whose text in VIEW equals the original's, trailing
newlines ignored, keeps its original bytes; a changed one is written
in the file's own line ending, and a changed body's `LineIds' block
is dropped.  Every other byte is copied.

If VIEW can't be mapped back, signals `twincat-st-refused' with data
\(MESSAGE POSITION), POSITION being the problem's 1-based character
position in VIEW."
  (let* ((object (twincat-st--read-object bytes))
         (texts (progn (twincat-st--check-kind object)
                       (twincat-st--parse-view view object)))
         (eol (twincat-st--object-eol object))
         (out bytes)
         edits)
    ;; EDITS holds (BEG END . REPLACEMENT) for each span of BYTES replaced.
    (dolist (section (twincat-st--object-sections object))
      (let* ((key (twincat-st--section-key section))
             (new (cdr (assoc key texts))))
        (when (and new
                   (not (equal (twincat-st--norm new)
                               (twincat-st--norm (twincat-st--section-text section)))))
          (push (cons (twincat-st--section-beg section)
                      (cons (twincat-st--section-end section)
                            (twincat-st--cdata (twincat-st--new-text key new) eol)))
                edits)
          (when (eq (car (last key)) 'body)
            (let ((name (mapconcat #'identity
                                   (cons (twincat-st--object-name object) (butlast key))
                                   ".")))
              (dolist (block (twincat-st--object-line-ids object))
                (when (equal (car block) name)
                  (push (cons (cadr block) (cons (cddr block) "")) edits))))))))
    ;; Splice from the last edit back, so earlier offsets hold.
    (dolist (edit (sort edits :key #'car :reverse t))
      (setq out (concat (substring out 0 (car edit))
                        (cddr edit)
                        (substring out (cadr edit)))))
    out))

;;;; Files, as bytes

(defun twincat-st--read-bytes (file)
  "Return FILE's contents as a unibyte string, no coding system applied."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion))
      (insert-file-contents-literally file))
    (buffer-string)))

(defun twincat-st--error-message (err)
  "Return a one-line message for the error ERR."
  (if (eq (car err) 'twincat-st-refused)
      (concat "can't write the view back: " (nth 1 err))
    (error-message-string err)))

;;;; The visited buffer

;; Like `archive-mode': the buffer holds the view, the file's bytes
;; are kept buffer-locally, and saving goes through
;; `write-contents-functions', which merges and writes the bytes
;; itself.

(defconst twincat-st--object-file-regexp "\\.Tc\\(?:DUT\\|GVL\\|IO\\|POU\\)\\'"
  "Names of the object files twincat-st shows as views.")

(defvar-local twincat-st--bytes nil
  "The visited object file's bytes, as last read or written.
Saving maps the view onto these.")

(defun twincat-st--holds-xml-p ()
  "Return non-nil if the buffer holds an object file's XML.
After `recover-this-file' it holds an auto-saved view instead."
  (save-excursion
    (goto-char (point-min))
    (looking-at-p "\ufeff?<\\?xml")))

(defun twincat-st--visit ()
  "Show the visited object file in this buffer as its view.
The buffer normally holds the file's XML, which the view replaces.  If
it holds a view already -- one `recover-this-file' restored, say -- the
text and its modified state are left alone and only the file's bytes
are read, for saving to map the view onto."
  (let ((bytes (twincat-st--read-bytes buffer-file-name)))
    (when (twincat-st--holds-xml-p)
      (let ((view (twincat-st-view bytes)))
        (let ((inhibit-read-only t)
              (buffer-undo-list t))
          (erase-buffer)
          (insert view))
        (unless (eq buffer-undo-list t)
          (setq buffer-undo-list nil))
        (set-buffer-modified-p nil)
        (setq buffer-saved-size (buffer-size))))
    (setq twincat-st--bytes bytes)
    ;; The buffer holds the view's text now, not the file's encoding.
    (setq buffer-file-coding-system 'utf-8-unix)
    (add-hook 'write-contents-functions #'twincat-st--save nil t)))

(defun twincat-st--render (bytes)
  "Make the buffer show the view of BYTES, as a fresh visit would.
BYTES become the file's bytes that saving maps the view onto.  Only
the text that differs is replaced, so point, marks and undo are kept;
the buffer is left unmodified."
  (let ((view (twincat-st-view bytes))
        (buffer (current-buffer))
        (inhibit-read-only t))
    (with-temp-buffer
      (insert view)
      (let ((source (current-buffer)))
        (with-current-buffer buffer
          (replace-region-contents (point-min) (point-max) source))))
    (setq twincat-st--bytes bytes)
    (set-buffer-modified-p nil)))

(defvar revert-buffer-preserve-modes)

(defun twincat-st--revert-insert (file-name auto-save-p)
  "Reread the visited object file, for `revert-buffer'.
For `revert-buffer-insert-file-contents-function': re-render the view
from FILE-NAME's bytes.  Reverting from an auto-save file (AUTO-SAVE-P
non-nil) restores the view it holds; a file this package can no longer
show as a view is shown as `twincat-st-mode' shows it on a visit."
  (unless (and (not auto-save-p)
               twincat-st--bytes
               (condition-case nil
                   (let ((bytes (twincat-st--read-bytes file-name)))
                     ;; The file on disk is the visited one from now:
                     ;; re-rendering is no edit of a superseded file.
                     (set-visited-file-modtime)
                     (twincat-st--render bytes)
                     t)
                 (twincat-st-error nil)))
    (revert-buffer-insert-file-contents--default-function file-name auto-save-p)
    ;; Have `revert-buffer' run the mode again on what was read, as
    ;; on a visit, even when it would keep the modes.
    (when revert-buffer-in-progress
      (setq revert-buffer-preserve-modes nil))))

(defun twincat-st--save ()
  "Write the view back onto the visited object file.
For `write-contents-functions': merges the view with the file's bytes,
backs the file up, writes the new bytes untouched and returns t.  If
the view can't be mapped back, moves point to the problem and signals
a `user-error', writing nothing."
  (let ((new (condition-case err
                 (twincat-st-write (buffer-substring-no-properties
                                    (point-min) (point-max))
                                   twincat-st--bytes)
               (twincat-st-refused
                (goto-char (nth 2 err))
                (user-error "%s" (twincat-st--error-message err)))))
        (setmodes (backup-buffer)))
    (let ((coding-system-for-write 'no-conversion))
      (write-region new nil buffer-file-name nil t))
    (when setmodes
      (with-demoted-errors "Error setting file modes: %S"
        (set-file-modes buffer-file-name (nth 0 setmodes))
        (set-file-extended-attributes buffer-file-name (nth 1 setmodes))))
    (twincat-st--render new)
    ;; `basic-save-buffer' takes this as the buffer's coding system;
    ;; keep the view's, so auto-save writes the view as text.
    (setq last-coding-system-used 'utf-8-unix)
    t))

;;;###autoload
(define-derived-mode twincat-st-mode prog-mode "TwinCAT-ST"
  "Major mode for the ST view of a TwinCAT object file.
Visiting a `.TcPOU', `.TcDUT', `.TcGVL' or `.TcIO' file shows its ST
view; saving maps the view back onto the file, rewriting only what
changed.  After a save, and on `revert-buffer', the view is re-rendered
from the file.  \\[twincat-st-open-xml] shows the file's XML.  An object
file of a kind not supported yet is shown as it is, read-only."
  (twincat-st--setup-editing)
  (when (and buffer-file-name
             (string-match-p twincat-st--object-file-regexp buffer-file-name))
    (setq-local revert-buffer-insert-file-contents-function
                #'twincat-st--revert-insert)
    (condition-case err
        (twincat-st--visit)
      (twincat-st-unsupported
       (setq buffer-read-only t)
       (message "%s: %s, shown read-only"
                (file-name-nondirectory buffer-file-name)
                (error-message-string err))))))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.Tc\\(?:DUT\\|GVL\\|IO\\|POU\\)\\'" . twincat-st-mode))

;;;###autoload
(defun twincat-st-open-xml (file)
  "Show the object file FILE's XML, read-only, in `nxml-mode'.
Interactively, FILE is the visited file, or read if the buffer visits
none.  The XML shows in a buffer of its own that visits no file, so
the view stays the file's buffer.  Return that buffer."
  (interactive
   (list (or buffer-file-name
             (read-file-name "Object file: " nil nil t))))
  (let* ((file (expand-file-name file))
         (buffer (get-buffer-create
                  (format "%s (XML)" (file-name-nondirectory file)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert-file-contents file))
      (setq default-directory (file-name-directory file))
      (nxml-mode)
      (set-buffer-modified-p nil)
      (setq buffer-read-only t)
      (goto-char (point-min)))
    (pop-to-buffer buffer)
    buffer))

;;;; Command line

(defun twincat-st--batch-fail (status format &rest args)
  "Print `twincat-st: ' and FORMAT with ARGS to stderr; exit with STATUS."
  (message "twincat-st: %s" (apply #'format format args))
  (kill-emacs status))

(defun twincat-st--batch-output (bytes)
  "Write the unibyte string BYTES to stdout, untouched."
  (let ((coding-system-for-write 'no-conversion))
    (write-region bytes nil "/dev/stdout" t 'quiet)))

(defun twincat-st-batch ()
  "Run the `twincat-st' command on `command-line-args-left', then exit.
`show FILE' prints FILE's ST view; `write FILE' rewrites FILE from a
view read on stdin.  Exits 0 on success, 1 when FILE can't be read or
the view can't be mapped back (writing nothing), 2 on bad arguments."
  (let ((args command-line-args-left))
    (setq command-line-args-left nil)
    (pcase args
      ((or `("show" ,file) `("write" ,file))
       (condition-case err
           (let ((bytes (twincat-st--read-bytes file)))
             (if (equal (car args) "show")
                 (twincat-st--batch-output
                  (encode-coding-string (twincat-st-view bytes) 'utf-8-unix))
               (let* ((view (decode-coding-string
                             (twincat-st--read-bytes "/dev/stdin") 'utf-8-auto))
                      (new (twincat-st-write view bytes)))
                 (unless (equal new bytes)
                   (let ((coding-system-for-write 'no-conversion))
                     (write-region new nil file nil 'quiet))))))
         ((twincat-st-error file-error)
          (twincat-st--batch-fail 1 "%s: %s" file (twincat-st--error-message err))))
       (kill-emacs 0))
      (_ (twincat-st--batch-fail
          2 "usage: twincat-st show FILE | twincat-st write FILE < VIEW")))))

(provide 'twincat-st)
;;; twincat-st.el ends here
