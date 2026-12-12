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
;; the file's line ending, "\n" or "\r\n".
(cl-defstruct (twincat-st--object (:constructor twincat-st--object-create))
  kind eol sections)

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
        (pos 0) stack kind sections)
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
                            "Unknown object element <%s>" element))))
          (let ((part (cdr (assoc element twincat-st--section-parts))))
            (cond
             ((and part (not empty))
              (let ((close (concat "</" element ">")))
                (unless (string-search close bytes end)
                  (twincat-st--unreadable "Unclosed <%s>" element))
                (let ((content-end (string-search close bytes end)))
                  (push (twincat-st--section-create
                         :key (append (mapcar #'cdr (reverse (butlast stack 2)))
                                      (list part))
                         :beg end :end content-end
                         :text (twincat-st--decode
                                (substring bytes end content-end)))
                        sections)
                  (setq end (+ content-end (length close))))))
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
     :sections (nreverse sections))))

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

(defun twincat-st--check-kind (object)
  "Signal `twincat-st-unsupported' unless OBJECT's kind is supported."
  (unless (memq (twincat-st--object-kind object) '(dut gvl))
    (signal 'twincat-st-unsupported (list (twincat-st--object-kind object)))))

(defun twincat-st-view (bytes)
  "Return the ST view of the object file BYTES, a unibyte string.
The view is a string with LF line ends, ending in one newline.  A
DUT's or GVL's view is its declaration alone.  Signals
`twincat-st-unreadable' if BYTES is not an object file, and
`twincat-st-unsupported' for a kind not supported yet."
  (let ((object (twincat-st--read-object bytes)))
    (twincat-st--check-kind object)
    (concat (twincat-st--norm (or (twincat-st--object-text object '(declaration))
                                  ""))
            "\n")))

;;;; ST view -> sections

(defun twincat-st--refuse (view pos format &rest args)
  "Refuse VIEW at character offset POS, with a message from FORMAT and ARGS.
The message is prefixed with the line number of POS."
  (signal 'twincat-st-refused
          (list (format "Line %d: %s"
                        (1+ (cl-count ?\n view :end pos))
                        (apply #'format format args))
                (1+ pos))))

(defconst twincat-st--reserved-line-regexp
  (concat "^\\(?:"
          (regexp-opt '("END_METHOD" "END_PROPERTY" "GET" "END_GET" "SET" "END_SET"
                        "END_FUNCTION_BLOCK" "END_PROGRAM" "END_FUNCTION"
                        "END_INTERFACE" "(*@ body *)"))
          "\\|{folder '[^\n]*'}"
          "\\|\\(?:METHOD\\|PROPERTY\\)\\_>[^\n]*"
          "\\)[ \t]*$")
  "A line the view generates, or one that starts a member.")

(defun twincat-st--parse-view (view object)
  "Return VIEW's sections for OBJECT as an alist of (KEY . TEXT).
Signals `twincat-st-refused' when VIEW can't be mapped onto OBJECT."
  (let ((case-fold-search nil))
    (when (string-match twincat-st--reserved-line-regexp view)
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
in the file's own line ending.  Every other byte is copied.

If VIEW can't be mapped back, signals `twincat-st-refused' with data
\(MESSAGE POSITION), POSITION being the problem's 1-based character
position in VIEW."
  (let* ((object (twincat-st--read-object bytes))
         (texts (progn (twincat-st--check-kind object)
                       (twincat-st--parse-view view object)))
         (eol (twincat-st--object-eol object))
         (out bytes))
    ;; Splice from the last section back, so earlier offsets hold.
    (dolist (section (reverse (twincat-st--object-sections object)))
      (let* ((key (twincat-st--section-key section))
             (new (cdr (assoc key texts))))
        (when (and new
                   (not (equal (twincat-st--norm new)
                               (twincat-st--norm (twincat-st--section-text section)))))
          (setq out (concat (substring out 0 (twincat-st--section-beg section))
                            (twincat-st--cdata (twincat-st--new-text key new) eol)
                            (substring out (twincat-st--section-end section)))))))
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

(defconst twincat-st--object-file-regexp "\\.Tc\\(?:DUT\\|GVL\\)\\'"
  "Names of the object files twincat-st shows as views.")

(defvar-local twincat-st--bytes nil
  "The visited object file's bytes, as last read or written.
Saving maps the view onto these.")

(defun twincat-st--visit ()
  "Replace the visited object file's text in this buffer with its view."
  (let* ((bytes (twincat-st--read-bytes buffer-file-name))
         (view (twincat-st-view bytes)))
    (let ((inhibit-read-only t)
          (buffer-undo-list t))
      (erase-buffer)
      (insert view))
    (setq twincat-st--bytes bytes)
    (unless (eq buffer-undo-list t)
      (setq buffer-undo-list nil))
    (set-buffer-modified-p nil)
    ;; The buffer holds the view's text now, not the file's encoding.
    (setq buffer-file-coding-system 'utf-8-unix)
    (setq buffer-saved-size (buffer-size))
    (add-hook 'write-contents-functions #'twincat-st--save nil t)))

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
    (setq twincat-st--bytes new)
    ;; `basic-save-buffer' takes this as the buffer's coding system;
    ;; keep the view's, so auto-save writes the view as text.
    (setq last-coding-system-used 'utf-8-unix)
    t))

;;;###autoload
(define-derived-mode twincat-st-mode prog-mode "TwinCAT-ST"
  "Major mode for the ST view of a TwinCAT object file.
Visiting a `.TcDUT' or `.TcGVL' file shows its ST view; saving maps
the view back onto the file, rewriting only what changed."
  (twincat-st--setup-editing)
  (when (and buffer-file-name
             (string-match-p twincat-st--object-file-regexp buffer-file-name))
    (twincat-st--visit)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.Tc\\(?:DUT\\|GVL\\)\\'" . twincat-st-mode))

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
