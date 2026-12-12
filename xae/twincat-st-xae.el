;;; twincat-st-xae.el --- The XAE round-trip check  -*- lexical-binding: t; -*-

;;; Commentary:

;; `make xae-check': proof against TwinCAT XAE itself that the package
;; writes what XAE writes.  On demand and before each tagged release;
;; never part of `make check' or CI.
;;
;; Configured by the environment:
;;
;;   TWINCAT_ST_XAE_HOST      SSH alias of the Windows VM running XAE
;;   TWINCAT_ST_XAE_DIR       a scratch PLC project (its .plcproj
;;                            directory) inside the VM's share, as
;;                            seen from here
;;   TWINCAT_ST_XAE_SOLUTION  the solution holding it, as a path on the VM
;;   TWINCAT_ST_XAE_TIMEOUT   seconds XAE may run (default 900); then
;;                            the driver kills it
;;   TWINCAT_ST_XAE_FILES     corpus object files to check besides the
;;                            fixtures, colon-separated
;;   TWINCAT_ST_XAE_KEEP      a local directory to keep failing pairs in,
;;                            as compared, for diffing
;;
;; The driver, xae-check.ps1, and its plan are copied with scp into
;; ~/twincat-st-xae on the VM and removed afterwards.  The solution's
;; .tsproj names the PLC project's directory, so the driver needs no
;; share path of its own.
;; Every object file is copied into a folder `XaeCheck' of the scratch
;; project and registered in its .plcproj.  Per file the check makes
;; six edits, one after the other, each through the package (an edited
;; ST view written by `twincat-st-write'): change the body, change the
;; declaration, add a method, add a property with `Get', add a method
;; in a new folder, delete a member.  For each, XAE is given the same
;; section texts through the Automation Interface -- the sections the
;; package's file holds that differ from before the edit, members
;; created and deleted to match -- and its file is compared with the
;; package's.  All of it in one XAE session, driven by xae-check.ps1.
;; Edits that don't apply to a kind (a DUT has no body, a FUNCTION no
;; methods) are reported as such.
;;
;; Pass: equal modulo line ends (LF), member order (both sorted by
;; name, case-insensitively), the ProductVersion attribute and LineIds
;; blocks (both removed); GUIDs new in the file masked, so new members
;; match by name; an interface's accessors left out, as XAE cannot set
;; their text.
;;
;; "Add a member in a new folder": the Automation Interface cannot
;; create a member inside a folder, nor move one into it.  XAE creates
;; the folder (CreateChild 601) and the method at the top level, and
;; the method is compared without its FolderPath attribute.  The
;; folder element itself is compared in full.
;;
;; Output names files, edits and line numbers only, never their
;; content: corpus files are company code.  The scratch project is
;; restored byte for byte afterwards, and the VM's solution directory
;; by the driver.

;;; Code:

(require 'cl-lib)
(require 'twincat-st)

;;;; The comparison

(defconst twincat-st-xae--guid-regexp
  "{[[:xdigit:]]\\{8\\}-[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{12\\}}"
  "A braced GUID.")

(defun twincat-st-xae--member-text (bytes member itf unfoldered)
  "Return the lines of MEMBER in BYTES as compared.
Without its FolderPath if its name is in UNFOLDERED; without its
accessors if ITF, the object an interface."
  (let* ((element (twincat-st--member-element member))
         (beg (twincat-st--element-beg element))
         (text (substring bytes beg (twincat-st--element-end element)))
         (tag-end (- (twincat-st--element-tag-end element) beg)))
    (when itf
      (dolist (accessor (reverse (twincat-st--member-accessors member)))
        (setq text (concat (substring text 0 (- (twincat-st--element-beg accessor) beg))
                           (substring text (- (twincat-st--element-end accessor) beg))))))
    (if (member (twincat-st--member-name member) unfoldered)
        (concat (replace-regexp-in-string " FolderPath=\"[^\"]*\"" ""
                                          (substring text 0 tag-end) t t)
                (substring text tag-end))
      text)))

(defun twincat-st-xae-normalise (bytes original &optional unfoldered)
  "Return the object file BYTES as the check compares it.
ORIGINAL is the file before any edit: GUIDs not in it are masked.
Line ends become LF; the ProductVersion attribute and LineIds blocks
go; methods and properties are sorted by name, case-insensitively.
An interface's accessors are left out.  Members named in UNFOLDERED
lose their FolderPath attribute."
  (let* ((case-fold-search nil)
         (text (replace-regexp-in-string
                twincat-st-xae--guid-regexp
                (lambda (guid) (if (string-search guid original) guid "{new}"))
                (string-replace "\r\n" "\n" bytes) t t)))
    (when (string-match "<TcPlcObject[^>]*?\\( ProductVersion=\"[^\"]*\"\\)" text)
      (setq text (replace-match "" t t text 1)))
    (let* ((object (twincat-st--read-object text))
           (itf (eq (twincat-st--object-kind object) 'itf))
           (members (twincat-st--object-members object))
           (cuts (sort (append (mapcar #'cdr (twincat-st--object-line-ids object))
                               (mapcar (lambda (member)
                                         (let ((element (twincat-st--member-element member)))
                                           (cons (twincat-st--element-beg element)
                                                 (twincat-st--element-end element))))
                                       members))
                       :key #'car))
           (first (and members (twincat-st--element-beg
                                (twincat-st--member-element (car members)))))
           (sorted (mapconcat
                    (lambda (member)
                      (twincat-st-xae--member-text text member itf unfoldered))
                    (sort members :key (lambda (member)
                                         (downcase (twincat-st--member-name member))))
                    ""))
           (pos 0) pieces)
      (dolist (cut cuts)
        (push (substring text pos (car cut)) pieces)
        (when (eql (car cut) first)
          (push sorted pieces))
        (setq pos (cdr cut)))
      (push (substring text pos) pieces)
      (apply #'concat (nreverse pieces)))))

;;;; The edits

(defconst twincat-st-xae-edits
  '(body declaration method property folder delete)
  "The edits made to each file, in order, each on the file the last left.")

(defconst twincat-st-xae--comment "// twincat-st xae-check"
  "The line the body and declaration edits add.")

(defun twincat-st-xae--member-blocks (object)
  "Return OBJECT's members as (NAME . VIEW-LINES), in file order."
  (mapcar (lambda (member)
            (cons (twincat-st--member-name member)
                  (twincat-st--member-lines object member)))
          (twincat-st--object-members object)))

(defun twincat-st-xae--render (kind declaration body blocks closing)
  "Return the view of an object of KIND made of these parts.
DECLARATION and BODY are section texts, BLOCKS its members as
\(NAME . VIEW-LINES), CLOSING its closing line."
  (if (memq kind '(dut gvl))
      (concat (twincat-st--norm declaration) "\n")
    (concat (mapconcat
             #'identity
             (append (if blocks
                         (append (twincat-st--lines declaration)
                                 (mapcan (lambda (block) (cons "" (copy-sequence (cdr block))))
                                         blocks)
                                 (let ((lines (twincat-st--lines body)))
                                   (and lines (cons "" lines))))
                       (twincat-st--pair declaration body))
                     (list closing))
             "\n")
            "\n")))

(defun twincat-st-xae--new-member (kind lines body)
  "Return the view lines of a new member: LINES, BODY too if KIND has bodies."
  (append lines (and (eq kind 'pou) (list body))))

(defun twincat-st-xae--add (parts name lines)
  "Return PARTS, (DECLARATION BODY BLOCKS), with member NAME of LINES last."
  (list (nth 0 parts) (nth 1 parts) (append (nth 2 parts) (list (cons name lines)))))

(defun twincat-st-xae--edit (edit kind closing parts victim)
  "Return PARTS, (DECLARATION BODY BLOCKS), with EDIT made, or nil.
Nil when EDIT doesn't apply to an object of KIND closed by CLOSING.
VICTIM is the name of the member the delete edit removes, or nil."
  (pcase-let ((`(,declaration ,body ,blocks) parts)
              (members (or (eq kind 'itf)
                           (member closing '("END_FUNCTION_BLOCK" "END_PROGRAM")))))
    (pcase edit
      ('body
       (and (eq kind 'pou)
            (let ((old (twincat-st--norm (or body ""))))
              (list declaration
                    (concat old (if (equal old "") "" "\n") twincat-st-xae--comment)
                    blocks))))
      ('declaration
       (list (concat twincat-st-xae--comment "\n" declaration) body blocks))
      ('method
       (and members
            (twincat-st-xae--add
             parts "XaeCheckMethod"
             (append (twincat-st-xae--new-member
                      kind '("METHOD XaeCheckMethod : BOOL"
                             "VAR_INPUT" "\tx\t: INT;" "END_VAR")
                      "XaeCheckMethod := x > 0;")
                     '("END_METHOD")))))
      ('property
       (and members
            (twincat-st-xae--add
             parts "XaeCheckProperty"
             (append '("PROPERTY XaeCheckProperty : INT" "GET")
                     (twincat-st-xae--new-member kind '("VAR" "END_VAR")
                                                 "XaeCheckProperty := 1;")
                     '("END_GET" "END_PROPERTY")))))
      ('folder
       (and members
            (twincat-st-xae--add
             parts "XaeCheckFolded"
             (append '("{folder 'XaeCheckFolder'}")
                     (twincat-st-xae--new-member kind '("METHOD XaeCheckFolded : BOOL")
                                                 "XaeCheckFolded := FALSE;")
                     '("END_METHOD")))))
      ('delete
       (and victim (assoc victim blocks)
            (list declaration body
                  (cl-remove victim blocks :key #'car :test #'equal)))))))

;;;; What XAE is asked to do

;; An operation is one of
;;   (set PATH PART TEXT)     set the declaration or body of the tree item
;;   (create PATH NAME TYPE)  create child NAME of TYPE, `method',
;;                            `property', `get', `set' or `folder'
;;   (delete PATH NAME)       delete child NAME
;; PATH lists the names of the tree items from the object down.

(defun twincat-st-xae--path (object member unfoldered)
  "Return the tree path of OBJECT's MEMBER in XAE.
Members in UNFOLDERED were created by the check at the top level."
  (append (list (twincat-st--object-name object))
          (let ((folder (twincat-st--member-folder member)))
            (and folder
                 (not (member (twincat-st--member-name member) unfoldered))
                 (split-string folder "\\\\")))
          (list (twincat-st--member-name member))))

(defun twincat-st-xae--section-path (object key unfoldered)
  "Return the tree path holding OBJECT's section KEY, and its part.
Return (PATH . PART).  UNFOLDERED is as for `twincat-st-xae--path'."
  (let ((part (car (last key))))
    (if (= (length key) 1)
        (cons (list (twincat-st--object-name object)) part)
      (let ((member (cl-find (car key) (twincat-st--object-members object)
                             :key #'twincat-st--member-name :test #'equal)))
        (cons (append (twincat-st-xae--path object member unfoldered)
                      (and (= (length key) 3) (list (cadr key))))
              part)))))

(defun twincat-st-xae--member-names (object)
  "Return the names of OBJECT's members."
  (mapcar #'twincat-st--member-name (twincat-st--object-members object)))

(defun twincat-st-xae--create-ops (new member unfoldered)
  "Return the operations creating NEW's MEMBER in XAE and setting its text.
UNFOLDERED is as for `twincat-st-xae--path'.  An interface's
accessors are created but their text is not set: XAE cannot."
  (let* ((name (twincat-st--member-name member))
         (itf (eq (twincat-st--object-kind new) 'itf))
         (path (twincat-st-xae--path new member unfoldered))
         (ops (list (list 'create (butlast path) name (twincat-st--member-kind member))))
         accessors)
    (dolist (section (twincat-st--object-sections new))
      (let ((key (twincat-st--section-key section)))
        (when (equal (car key) name)
          (when (and (= (length key) 3) (not (member (cadr key) accessors)))
            (push (cadr key) accessors)
            (push (list 'create path (cadr key) (intern (downcase (cadr key)))) ops))
          (unless (and itf (= (length key) 3))
            (push (list 'set (append path (and (= (length key) 3) (list (cadr key))))
                        (car (last key)) (twincat-st--section-text section))
                  ops)))))
    (nreverse ops)))

(defun twincat-st-xae--ops (old new unfoldered)
  "Return the operations taking XAE's object from OLD to NEW.
OLD and NEW are `twincat-st--object's.  UNFOLDERED lists the members
the check created at the top level in XAE.  Return (OPS . UNFOLDERED),
UNFOLDERED with the members created here in a folder added: XAE
cannot create a member in a folder."
  (let ((name (twincat-st--object-name new))
        (old-folders (mapcar #'car (twincat-st--object-folders old)))
        ops)
    (dolist (folder (twincat-st--object-folders new))
      (unless (member (car folder) old-folders)
        (push (list (list 'create (cons name (butlast (car folder)))
                          (car (last (car folder))) 'folder))
              ops)))
    (dolist (member (twincat-st--object-members old))
      (unless (member (twincat-st--member-name member) (twincat-st-xae--member-names new))
        (let ((path (twincat-st-xae--path old member unfoldered)))
          (push (list (list 'delete (butlast path) (car (last path)))) ops))))
    (dolist (member (twincat-st--object-members new))
      (unless (member (twincat-st--member-name member) (twincat-st-xae--member-names old))
        (when (twincat-st--member-folder member)
          (setq unfoldered (append unfoldered (list (twincat-st--member-name member)))))
        (push (twincat-st-xae--create-ops new member unfoldered) ops)))
    (dolist (section (twincat-st--object-sections new))
      (let* ((key (twincat-st--section-key section))
             (old-text (twincat-st--object-text old key)))
        (when (and old-text
                   (not (equal old-text (twincat-st--section-text section)))
                   (not (and (eq (twincat-st--object-kind new) 'itf) (= (length key) 3))))
          (let ((where (twincat-st-xae--section-path new key unfoldered)))
            (push (list (list 'set (car where) (cdr where)
                              (twincat-st--section-text section)))
                  ops)))))
    (cons (apply #'append (nreverse ops)) unfoldered)))

(defun twincat-st-xae-steps (bytes)
  "Return the check's steps for the object file BYTES.
One step per edit in `twincat-st-xae-edits', each on the file the
last left, as a plist: :edit the edit; :bytes the file the package
writes for it, nil if the edit doesn't apply; :ops the operations
giving XAE the same section texts; :unfoldered the members XAE holds
at the top level that the package put in a folder."
  (twincat-st-view bytes)               ; Signals if not supported.
  (let* ((object (twincat-st--read-object bytes))
         (kind (twincat-st--object-kind object))
         ;; The first member, or for an object without one, the
         ;; method the check adds.
         (victim (or (car (twincat-st-xae--member-names object)) "XaeCheckMethod"))
         unfoldered)
    (mapcar
     (lambda (edit)
       (let* ((declaration (or (twincat-st--object-text object '(declaration)) ""))
              (closing (car (twincat-st--closing-line
                             (twincat-st--lines declaration) kind)))
              (parts (twincat-st-xae--edit
                      edit kind closing
                      (list declaration (twincat-st--object-text object '(body))
                            (twincat-st-xae--member-blocks object))
                      victim)))
         (if (not parts)
             (list :edit edit :bytes nil :ops nil :unfoldered unfoldered)
           (let* ((new-bytes (twincat-st-write
                              (apply #'twincat-st-xae--render kind
                                     (append parts (list closing)))
                              bytes))
                  (new (twincat-st--read-object new-bytes))
                  (ops (twincat-st-xae--ops object new unfoldered)))
             (setq unfoldered (cdr ops) bytes new-bytes object new)
             (list :edit edit :bytes new-bytes :ops (car ops)
                   :unfoldered unfoldered)))))
     twincat-st-xae-edits)))

;;;; Configuration

(defvar twincat-st-xae-ssh-program "ssh"
  "The ssh program.")

(defvar twincat-st-xae-scp-program "scp"
  "The scp program.")

(defconst twincat-st-xae--default-timeout 900
  "Seconds the XAE run may take unless TWINCAT_ST_XAE_TIMEOUT says otherwise.")

(defun twincat-st-xae--ssh-args (host &rest command)
  "Return ssh arguments running COMMAND on HOST, never prompting."
  (append (list "-o" "BatchMode=yes" "-o" "ConnectTimeout=15" host) command))

(defun twincat-st-xae-config ()
  "Return the check's settings from the environment, as a plist.
:host, :dir, :solution, :timeout (seconds), :plcproj (its file) and
:project (its name).  Signal `user-error', saying why, when a variable
is unset, the directory holds no single .plcproj, or the host does
not answer."
  (let ((host (getenv "TWINCAT_ST_XAE_HOST"))
        (dir (getenv "TWINCAT_ST_XAE_DIR"))
        (solution (getenv "TWINCAT_ST_XAE_SOLUTION"))
        (timeout (getenv "TWINCAT_ST_XAE_TIMEOUT")))
    (let ((unset (cl-loop for (name . value) in `(("TWINCAT_ST_XAE_HOST" . ,host)
                                                  ("TWINCAT_ST_XAE_DIR" . ,dir)
                                                  ("TWINCAT_ST_XAE_SOLUTION" . ,solution))
                          unless (and value (not (equal value ""))) collect name)))
      (when unset
        (user-error "Not configured: set %s (see xae/twincat-st-xae.el)"
                    (mapconcat #'identity unset ", "))))
    (let ((projects (and (file-directory-p dir)
                         (directory-files dir t "\\.plcproj\\'"))))
      (unless (= (length projects) 1)
        (user-error "TWINCAT_ST_XAE_DIR %s does not hold exactly one .plcproj" dir))
      (unless (eq 0 (ignore-errors
                      (apply #'call-process twincat-st-xae-ssh-program nil nil nil
                             (twincat-st-xae--ssh-args host "exit"))))
        (user-error "The VM %s is unreachable over ssh" host))
      (list :host host :dir (file-name-as-directory (expand-file-name dir))
            :solution solution
            :timeout (if timeout (string-to-number timeout)
                       twincat-st-xae--default-timeout)
            :plcproj (car projects)
            :project (with-temp-buffer
                       (insert-file-contents (car projects))
                       (if (re-search-forward "<Name>\\([^<]+\\)</Name>" nil t)
                           (match-string 1)
                         (user-error "%s names no project" (car projects))))))))

;;;; Running commands

(defun twincat-st-xae--run (program args limit echo)
  "Run PROGRAM with ARGS for at most LIMIT seconds.
ECHO is called with each chunk of output as it comes.  Return
\(STATUS . OUTPUT), STATUS the exit status, or `timeout' if the limit
was reached and the process killed."
  (let* ((buffer (generate-new-buffer " *twincat-st-xae*" t))
         (process (make-process :name "twincat-st-xae" :buffer buffer
                                :command (cons program args)
                                :connection-type 'pipe :noquery t
                                :coding 'utf-8-dos
                                :filter (lambda (process string)
                                          (funcall echo string)
                                          (with-current-buffer (process-buffer process)
                                            (goto-char (point-max))
                                            (insert string)))
                                :sentinel #'ignore))
         (deadline (+ (float-time) limit)))
    (unwind-protect
        (progn
          (while (and (process-live-p process) (< (float-time) deadline))
            (accept-process-output process 0.2))
          (if (process-live-p process)
              (progn (delete-process process) (cons 'timeout (with-current-buffer buffer
                                                               (buffer-string))))
            (while (accept-process-output process 0))
            (cons (process-exit-status process)
                  (with-current-buffer buffer (buffer-string)))))
      (kill-buffer buffer))))

(defun twincat-st-xae--xae-pid (output)
  "Return the process id of XAE the driver printed in OUTPUT, or nil."
  (and (string-match "^##xae pid \\([0-9]+\\)" output)
       (match-string 1 output)))

;;;; The run

(defconst twincat-st-xae--folder "XaeCheck"
  "The folder of the scratch project the checked files are copied into.")

(defconst twincat-st-xae--remote-dir "twincat-st-xae"
  "The directory in the VM user's home the driver and its plan go to.")

(defconst twincat-st-xae--driver
  (expand-file-name "xae-check.ps1"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The XAE side of the check.")

(defconst twincat-st-xae--types
  '((pou (method . 609) (property . 611) (get . 613) (set . 614) (folder . 601))
    (itf (method . 610) (property . 612) (get . 654) (set . 655) (folder . 601)))
  "Automation Interface item types to create, by object kind.
An interface's method and property are types of their own: 609 and
611 are refused under an interface.")

(defun twincat-st-xae--read (file)
  "Return FILE's bytes, untouched."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion))
      (insert-file-contents-literally file))
    (buffer-string)))

(defun twincat-st-xae--write (file bytes)
  "Write BYTES to FILE, untouched."
  (let ((coding-system-for-write 'no-conversion))
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert bytes))))

(defun twincat-st-xae--fixtures (root)
  "Return the object files among the fixtures under ROOT, not the edited ones."
  (directory-files (expand-file-name "test/fixtures" root) t
                   "\\`[^.]+\\.Tc\\(?:DUT\\|GVL\\|IO\\|POU\\)\\'"))

(defun twincat-st-xae--files (root)
  "Return the files to check: the fixtures and TWINCAT_ST_XAE_FILES."
  (append (twincat-st-xae--fixtures root)
          (split-string (or (getenv "TWINCAT_ST_XAE_FILES") "") ":" t)))

(defun twincat-st-xae--op-json (kind op)
  "Return operation OP, for an object of KIND, as the driver reads it."
  (pcase op
    (`(set ,path ,part ,text)
     `((op . "set") (path . ,(vconcat path)) (part . ,(symbol-name part)) (text . ,text)))
    (`(create ,path ,name ,type)
     `((op . "create") (path . ,(vconcat path)) (name . ,name)
       (type . ,(cdr (assq type (cdr (assq kind twincat-st-xae--types)))))
       ;; A property needs a type to be created (an interface's
       ;; method too); the declaration set next replaces it.
       ,@(and (memq type '(method property)) '((info . "BOOL")))))
    (`(delete ,path ,name)
     `((op . "delete") (path . ,(vconcat path)) (name . ,name)))))

(defun twincat-st-xae--plcproj-entry (plcproj names)
  "Return PLCPROJ's text with the files NAMES registered in the check's folder."
  (let* ((text (twincat-st-xae--read plcproj))
         (eol (if (string-search "\r\n" text) "\r\n" "\n"))
         (group (concat "  <ItemGroup>" eol
                        (mapconcat (lambda (name)
                                     (concat "    <Compile Include=\"" twincat-st-xae--folder
                                             "\\" name "\">" eol
                                             "      <SubType>Code</SubType>" eol
                                             "    </Compile>" eol))
                                   names "")
                        "    <Folder Include=\"" twincat-st-xae--folder "\" />" eol
                        "  </ItemGroup>" eol))
         (at (string-search "  <ProjectExtensions" text)))
    (unless at (user-error "%s has no <ProjectExtensions>" plcproj))
    (concat (substring text 0 at) group (substring text at))))

(defun twincat-st-xae--snapshot (dir)
  "Return what DIR holds as an alist (RELATIVE-NAME . CONTENT).
CONTENT is a file's bytes, or `directory'."
  (mapcar (lambda (file)
            (cons (file-relative-name file dir)
                  (if (file-directory-p file) 'directory (twincat-st-xae--read file))))
          (directory-files-recursively dir "" t nil nil)))

(defun twincat-st-xae--restore (dir snapshot)
  "Make DIR hold exactly SNAPSHOT again; return non-nil if it does."
  (dolist (file (sort (directory-files-recursively dir "" t nil nil)
                      :key #'length :reverse t))
    (unless (assoc (file-relative-name file dir) snapshot)
      (if (file-directory-p file) (delete-directory file t) (delete-file file))))
  (dolist (entry snapshot)
    (let ((file (expand-file-name (car entry) dir)))
      (if (eq (cdr entry) 'directory)
          (make-directory file t)
        (unless (and (file-exists-p file) (equal (twincat-st-xae--read file) (cdr entry)))
          (make-directory (file-name-directory file) t)
          (twincat-st-xae--write file (cdr entry))))))
  (equal (twincat-st-xae--snapshot dir) snapshot))

(defun twincat-st-xae--first-difference (a b)
  "Return the number of the first line where A and B differ."
  (let ((la (split-string a "\n")) (lb (split-string b "\n")) (n 1))
    (while (and la lb (equal (car la) (car lb)))
      (setq la (cdr la) lb (cdr lb) n (1+ n)))
    n))

(defun twincat-st-xae--say (format &rest args)
  "Print FORMAT with ARGS and a newline to standard output."
  (princ (concat (apply #'format format args) "\n")))

(defun twincat-st-xae--check-files (config files)
  "Prepare FILES for CONFIG's scratch project.
Return a list of (NAME ORIGINAL KIND STEPS), NAME the file name in
the project; print and skip what can't be checked."
  (let ((existing (with-temp-buffer
                    (insert-file-contents (plist-get config :plcproj))
                    (let (names)
                      (while (re-search-forward "<Compile Include=\"\\([^\"]+\\)\"" nil t)
                        (push (downcase (file-name-nondirectory
                                         (string-replace "\\" "/" (match-string 1))))
                              names))
                      names)))
        checked)
    (dolist (file files)
      (condition-case err
          (let* ((bytes (twincat-st-xae--read file))
                 (object (twincat-st--read-object bytes))
                 (name (concat (twincat-st--object-name object) "."
                               (file-name-extension file))))
            (cond
             ((member (downcase name) existing)
              (twincat-st-xae--say "%s: skipped, the scratch project already has %s"
                                   file name))
             ((assoc name checked)
              (twincat-st-xae--say "%s: skipped, %s is checked already" file name))
             (t (push (list name bytes (twincat-st--object-kind object)
                            (twincat-st-xae-steps bytes))
                      checked))))
        (twincat-st-error
         (twincat-st-xae--say "%s: skipped, %s" file (car err)))
        (file-error
         (twincat-st-xae--say "%s: skipped, can't be read" file))))
    (nreverse checked)))

(defun twincat-st-xae--plan (config checked)
  "Return the driver's plan for the CHECKED files under CONFIG, as JSON."
  (json-serialize
   `((solution . ,(plist-get config :solution))
     (project . ,(plist-get config :project))
     (folder . ,twincat-st-xae--folder)
     (files . ,(vconcat
                (mapcar (pcase-lambda (`(,name ,_ ,kind ,steps))
                          `((file . ,name)
                            (steps . ,(vconcat
                                       (cl-loop for step in steps
                                                when (plist-get step :bytes)
                                                collect
                                                `((edit . ,(symbol-name (plist-get step :edit)))
                                                  (ops . ,(vconcat
                                                           (mapcar (lambda (op)
                                                                     (twincat-st-xae--op-json kind op))
                                                                   (plist-get step :ops))))))))))
                        checked))))))

(defun twincat-st-xae--remote (config limit &rest command)
  "Run the PowerShell COMMAND on CONFIG's host within LIMIT seconds."
  (twincat-st-xae--run twincat-st-xae-ssh-program
                       (apply #'twincat-st-xae--ssh-args (plist-get config :host) command)
                       limit #'ignore))

(defun twincat-st-xae--drive (config plan out)
  "Have XAE carry out PLAN on CONFIG's VM; copy its files into OUT.
Return the driver's output.  Kill XAE if it runs over the time limit."
  (let ((host (plist-get config :host))
        (local (make-temp-file "twincat-st-xae-" t)))
    (unwind-protect
        (let ((stage (expand-file-name twincat-st-xae--remote-dir local)))
          (make-directory (expand-file-name "out" stage) t)
          (copy-file twincat-st-xae--driver (expand-file-name "xae-check.ps1" stage))
          (twincat-st-xae--write (expand-file-name "plan.json" stage) plan)
          (twincat-st-xae--remote config 60 "Remove-Item -Recurse -Force -ErrorAction SilentlyContinue"
                                  twincat-st-xae--remote-dir)
          (unless (eq 0 (car (twincat-st-xae--run twincat-st-xae-scp-program
                                                  (list "-q" "-r" "-o" "BatchMode=yes" stage
                                                        (concat host ":"))
                                                  120 #'ignore)))
            (user-error "Could not copy the driver to %s" host))
          (let* ((dir twincat-st-xae--remote-dir)
                 (result (twincat-st-xae--run
                          twincat-st-xae-ssh-program
                          (twincat-st-xae--ssh-args
                           host "powershell" "-NoProfile" "-STA" "-ExecutionPolicy" "Bypass"
                           "-File" (concat dir "\\xae-check.ps1")
                           "-Plan" (concat dir "\\plan.json") "-Out" (concat dir "\\out")
                           "-Limit" (number-to-string (plist-get config :timeout)))
                          ;; The driver kills XAE at the limit and
                          ;; cleans up; this is the backstop should
                          ;; the driver itself hang.
                          (+ (plist-get config :timeout) 120)
                          (lambda (string) (princ (string-replace "\r" "" string)))))
                 (pid (twincat-st-xae--xae-pid (cdr result))))
            (when (string-search "##timeout" (cdr result))
              (twincat-st-xae--say "XAE ran over the time limit of %ds and was killed"
                                   (plist-get config :timeout)))
            (when (eq (car result) 'timeout)
              (twincat-st-xae--say "The driver hung%s" (if pid (format ": killing XAE (%s)" pid) ""))
              (when pid
                (twincat-st-xae--remote config 60 "taskkill" "/PID" pid "/T" "/F")))
            (twincat-st-xae--run twincat-st-xae-scp-program
                                 (list "-q" "-r" "-o" "BatchMode=yes"
                                       (concat host ":" dir "/out") local)
                                 300 #'ignore)
            (dolist (file (directory-files (expand-file-name "out" local) t "\\`[^.]"))
              (copy-file file (expand-file-name (file-name-nondirectory file) out) t))
            (twincat-st-xae--remote config 60 "Remove-Item -Recurse -Force -ErrorAction SilentlyContinue"
                                    dir)
            (cdr result)))
      (delete-directory local t))))

(defun twincat-st-xae--report (checked out log)
  "Compare and report each step of CHECKED against XAE's files in OUT.
LOG is the driver's output.  Return the number of failures.  Where
TWINCAT_ST_XAE_KEEP names a directory, each failing pair is kept there
as compared, NAME.EDIT.package and NAME.EDIT.xae, to diff."
  (let ((failures 0)
        (keep (getenv "TWINCAT_ST_XAE_KEEP")))
    (dolist (file checked)
      (pcase-let ((`(,name ,original ,_ ,steps) file))
        (dolist (step steps)
          (let* ((edit (plist-get step :edit))
                 (bytes (plist-get step :bytes))
                 (xae-file (expand-file-name (format "%s.%s" name edit) out))
                 (error (and (string-match (format "^##step %s %s error \\(.*\\)$"
                                                   (regexp-quote name) edit)
                                           log)
                             (match-string 1 log)))
                 (result
                  (cond
                   ((not bytes) "n/a")
                   (error (format "FAIL: XAE refused: %s" (string-trim error)))
                   ((not (file-exists-p xae-file)) "FAIL: not run")
                   (t (let* ((unfoldered (plist-get step :unfoldered))
                             (ours (twincat-st-xae-normalise bytes original unfoldered))
                             (theirs (twincat-st-xae-normalise
                                      (twincat-st-xae--read xae-file) original unfoldered)))
                        (if (equal ours theirs)
                            "pass"
                          (when keep
                            (make-directory keep t)
                            (twincat-st-xae--write
                             (expand-file-name (format "%s.%s.package" name edit) keep) ours)
                            (twincat-st-xae--write
                             (expand-file-name (format "%s.%s.xae" name edit) keep) theirs))
                          (format "FAIL: differs from line %d"
                                  (twincat-st-xae--first-difference ours theirs))))))))
            (when (string-prefix-p "FAIL" result)
              (setq failures (1+ failures)))
            (twincat-st-xae--say "%-28s %-12s %s" name edit result)))))
    failures))

(defun twincat-st-xae-check ()
  "Run the XAE round-trip check; for `make xae-check', in batch.
Exit 0 if every applicable edit passes, 1 if one fails, 2 if the
check refuses to run."
  (condition-case err
      (let* ((config (twincat-st-xae-config))
             (root (file-name-directory (directory-file-name
                                         (file-name-directory twincat-st-xae--driver))))
             (checked (twincat-st-xae--check-files config (twincat-st-xae--files root)))
             (dir (plist-get config :dir))
             (snapshot (twincat-st-xae--snapshot dir))
             (out (make-temp-file "twincat-st-xae-out-" t))
             failures)
        (unless checked (user-error "Nothing to check"))
        (unwind-protect
            (let ((folder (expand-file-name twincat-st-xae--folder dir)))
              (when (file-exists-p folder)
                (user-error "%s exists already" folder))
              (make-directory folder)
              (dolist (file checked)
                (twincat-st-xae--write (expand-file-name (car file) folder) (cadr file)))
              (twincat-st-xae--write (plist-get config :plcproj)
                                     (twincat-st-xae--plcproj-entry
                                      (plist-get config :plcproj) (mapcar #'car checked)))
              (twincat-st-xae--say "Checking %d files on %s" (length checked)
                                   (plist-get config :host))
              (let ((log (twincat-st-xae--drive config (twincat-st-xae--plan config checked) out)))
                (terpri)
                (setq failures (twincat-st-xae--report checked out log))))
          (twincat-st-xae--say (if (twincat-st-xae--restore dir snapshot)
                                   "Scratch project restored"
                                 "Scratch project NOT restored: check %s")
                               dir)
          (delete-directory out t))
        (twincat-st-xae--say (if (zerop failures) "xae-check passed"
                               (format "xae-check: %d failed" failures)))
        (kill-emacs (if (zerop failures) 0 1)))
    (user-error
     (message "xae-check refused: %s" (cadr err))
     (kill-emacs 2))))

(provide 'twincat-st-xae)
;;; twincat-st-xae.el ends here
