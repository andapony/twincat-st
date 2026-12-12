;;; twincat-st-xae-test.el --- The XAE round-trip check's local parts  -*- lexical-binding: t; -*-

;;; Commentary:

;; `make xae-check' runs on the VM and is never part of `make check'.
;; What it can be trusted with locally is tested here: the comparison
;; that decides a pass, the edits it makes through the package and the
;; Automation Interface operations it asks XAE for, its refusals, and
;; its time limit.

;;; Code:

(require 'twincat-st-test-support
         (expand-file-name "twincat-st-test-support.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(let ((load-prefer-newer t))
  (load (expand-file-name "xae/twincat-st-xae.el" twincat-st-test-root)
        nil :nomessage :nosuffix))

(defun twincat-st-xae-test-bytes (&rest lines)
  "Return LINES joined by LF as a unibyte string."
  (encode-coding-string (mapconcat #'identity lines "\n") 'utf-8-unix))

;;;; The comparison

(defconst twincat-st-xae-test-original
  (twincat-st-xae-test-bytes
   "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
   "<TcPlcObject Version=\"1.1.0.1\" ProductVersion=\"3.1.4024.12\">"
   "  <POU Name=\"FB_A\" Id=\"{00000000-0000-4000-8000-000000000001}\" SpecialFunc=\"None\">"
   "    <Declaration><![CDATA[FUNCTION_BLOCK FB_A"
   "]]></Declaration>"
   "    <Implementation>"
   "      <ST><![CDATA[x := 1;]]></ST>"
   "    </Implementation>"
   "    <Method Name=\"zeta\" Id=\"{00000000-0000-4000-8000-000000000002}\">"
   "      <Declaration><![CDATA[METHOD zeta"
   "]]></Declaration>"
   "      <Implementation>"
   "        <ST><![CDATA[]]></ST>"
   "      </Implementation>"
   "    </Method>"
   "    <Method Name=\"Alpha\" Id=\"{00000000-0000-4000-8000-000000000003}\">"
   "      <Declaration><![CDATA[METHOD Alpha"
   "]]></Declaration>"
   "      <Implementation>"
   "        <ST><![CDATA[]]></ST>"
   "      </Implementation>"
   "    </Method>"
   "    <LineIds Name=\"FB_A\">"
   "      <LineId Id=\"1\" Count=\"0\" />"
   "    </LineIds>"
   "  </POU>"
   "</TcPlcObject>")
  "An object file as the package keeps it: LF, members unsorted, LineIds.")

(defun twincat-st-xae-test-as-xae (bytes)
  "Return BYTES as XAE would write them: CRLF, no ProductVersion or LineIds.
The members are written in case-insensitive name order."
  (let ((text (replace-regexp-in-string " ProductVersion=\"[^\"]*\"" "" bytes t t)))
    (setq text (replace-regexp-in-string "    <LineIds[^\0]*?</LineIds>\n" "" text t t))
    ;; Swap the two methods, as XAE sorts them.
    (when (string-match "\\(    <Method Name=\"zeta\"[^\0]*?</Method>\n\\)\\(    <Method Name=\"Alpha\"[^\0]*?</Method>\n\\)"
                        text)
      (setq text (replace-match "\\2\\1" t nil text)))
    (string-replace "\n" "\r\n" text)))

(ert-deftest twincat-st-xae-test-same-modulo-what-xae-rewrites ()
  "Line ends, member order, ProductVersion and LineIds don't count."
  (let ((xae (twincat-st-xae-test-as-xae twincat-st-xae-test-original)))
    (should-not (equal xae twincat-st-xae-test-original))
    (should (equal (twincat-st-xae-normalise xae twincat-st-xae-test-original)
                   (twincat-st-xae-normalise twincat-st-xae-test-original
                                             twincat-st-xae-test-original)))))

(ert-deftest twincat-st-xae-test-code-counts ()
  "A difference in a section's text is a difference."
  (let ((xae (string-replace "x := 1;" "x := 2;"
                             (twincat-st-xae-test-as-xae twincat-st-xae-test-original))))
    (should-not (equal (twincat-st-xae-normalise xae twincat-st-xae-test-original)
                       (twincat-st-xae-normalise twincat-st-xae-test-original
                                                 twincat-st-xae-test-original)))))

(ert-deftest twincat-st-xae-test-attributes-count ()
  "A changed or missing attribute other than ProductVersion is a difference."
  (let ((xae (string-replace "SpecialFunc=\"None\"" ""
                             twincat-st-xae-test-original)))
    (should-not (equal (twincat-st-xae-normalise xae twincat-st-xae-test-original)
                       (twincat-st-xae-normalise twincat-st-xae-test-original
                                                 twincat-st-xae-test-original)))))

(ert-deftest twincat-st-xae-test-normalised-text ()
  "The normalised file, worked by hand."
  (should (equal (twincat-st-xae-normalise
                  (twincat-st-xae-test-as-xae twincat-st-xae-test-original)
                  twincat-st-xae-test-original)
                 (twincat-st-xae-test-bytes
                  "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
                  "<TcPlcObject Version=\"1.1.0.1\">"
                  "  <POU Name=\"FB_A\" Id=\"{00000000-0000-4000-8000-000000000001}\" SpecialFunc=\"None\">"
                  "    <Declaration><![CDATA[FUNCTION_BLOCK FB_A"
                  "]]></Declaration>"
                  "    <Implementation>"
                  "      <ST><![CDATA[x := 1;]]></ST>"
                  "    </Implementation>"
                  "    <Method Name=\"Alpha\" Id=\"{00000000-0000-4000-8000-000000000003}\">"
                  "      <Declaration><![CDATA[METHOD Alpha"
                  "]]></Declaration>"
                  "      <Implementation>"
                  "        <ST><![CDATA[]]></ST>"
                  "      </Implementation>"
                  "    </Method>"
                  "    <Method Name=\"zeta\" Id=\"{00000000-0000-4000-8000-000000000002}\">"
                  "      <Declaration><![CDATA[METHOD zeta"
                  "]]></Declaration>"
                  "      <Implementation>"
                  "        <ST><![CDATA[]]></ST>"
                  "      </Implementation>"
                  "    </Method>"
                  "  </POU>"
                  "</TcPlcObject>"))))

(defun twincat-st-xae-test-add-method (bytes name guid &optional folder)
  "Return BYTES with method NAME, Id GUID, added last, FOLDER its FolderPath."
  (string-replace
   "  </POU>"
   (concat "    <Method Name=\"" name "\" Id=\"" guid "\""
           (if folder (concat " FolderPath=\"" folder "\\\"") "") ">\n"
           "      <Declaration><![CDATA[METHOD " name "\n]]></Declaration>\n"
           "      <Implementation>\n"
           "        <ST><![CDATA[]]></ST>\n"
           "      </Implementation>\n"
           "    </Method>\n"
           "  </POU>")
   bytes))

(ert-deftest twincat-st-xae-test-new-guids-masked ()
  "A new member is matched by name; its GUID, new on both sides, is masked."
  (let ((ours (twincat-st-xae-test-add-method
               twincat-st-xae-test-original "Beta"
               "{11111111-1111-4111-8111-111111111111}"))
        (xae (twincat-st-xae-test-add-method
              twincat-st-xae-test-original "Beta"
              "{22222222-2222-4222-8222-222222222222}")))
    (should (equal (twincat-st-xae-normalise xae twincat-st-xae-test-original)
                   (twincat-st-xae-normalise ours twincat-st-xae-test-original)))))

(ert-deftest twincat-st-xae-test-old-guids-count ()
  "An existing member's GUID changed is a difference."
  (let ((xae (string-replace "000000000002" "000000000009"
                             twincat-st-xae-test-original)))
    (should-not (equal (twincat-st-xae-normalise xae twincat-st-xae-test-original)
                       (twincat-st-xae-normalise twincat-st-xae-test-original
                                                 twincat-st-xae-test-original)))))

(ert-deftest twincat-st-xae-test-unfoldered-members ()
  "A member named as unfoldered is compared without its FolderPath."
  (let ((ours (twincat-st-xae-test-add-method
               twincat-st-xae-test-original "Beta"
               "{11111111-1111-4111-8111-111111111111}" "Grp"))
        (xae (twincat-st-xae-test-add-method
              twincat-st-xae-test-original "Beta"
              "{22222222-2222-4222-8222-222222222222}")))
    (should-not (equal (twincat-st-xae-normalise xae twincat-st-xae-test-original)
                       (twincat-st-xae-normalise ours twincat-st-xae-test-original)))
    (should (equal (twincat-st-xae-normalise xae twincat-st-xae-test-original '("Beta"))
                   (twincat-st-xae-normalise ours twincat-st-xae-test-original
                                             '("Beta"))))))

(ert-deftest twincat-st-xae-test-interface-accessors-excluded ()
  "An interface's accessors are left out; a POU's are not."
  (let* ((itf (lambda (get)
                (twincat-st-xae-test-bytes
                 "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
                 "<TcPlcObject Version=\"1.1.0.1\">"
                 "  <Itf Name=\"I_A\" Id=\"{00000000-0000-4000-8000-000000000001}\">"
                 "    <Declaration><![CDATA[INTERFACE I_A"
                 "]]></Declaration>"
                 "    <Property Name=\"P\" Id=\"{00000000-0000-4000-8000-000000000002}\">"
                 "      <Declaration><![CDATA[PROPERTY P : INT]]></Declaration>"
                 "      <Get Name=\"Get\" Id=\"{00000000-0000-4000-8000-000000000003}\">"
                 (concat "        <Declaration><![CDATA[" get "]]></Declaration>")
                 "      </Get>"
                 "    </Property>"
                 "  </Itf>"
                 "</TcPlcObject>")))
         (a (funcall itf "VAR\nEND_VAR\n"))
         (b (funcall itf "")))
    (should (equal (twincat-st-xae-normalise a a) (twincat-st-xae-normalise b a)))
    (let ((pou (lambda (bytes) (string-replace "Itf" "POU" bytes))))
      (should-not (equal (twincat-st-xae-normalise (funcall pou a) (funcall pou a))
                         (twincat-st-xae-normalise (funcall pou b) (funcall pou a)))))))

;;;; The edits, and what XAE is asked to do

(defun twincat-st-xae-test-steps (fixture)
  "Return FIXTURE's steps as (EDIT APPLIES OPS UNFOLDERED)."
  (mapcar (lambda (step)
            (list (plist-get step :edit) (and (plist-get step :bytes) t)
                  (plist-get step :ops) (plist-get step :unfoldered)))
          (twincat-st-xae-steps (twincat-st-test-bytes (twincat-st-test-fixture fixture)))))

(ert-deftest twincat-st-xae-test-steps-of-a-function-block ()
  "Six edits, each one's Automation Interface operations, worked by hand."
  (should
   (equal
    (twincat-st-xae-test-steps "FB_Shape.TcPOU")
    '((body t
            ((set ("FB_Shape") body "sides := MAX(sides, 3);\n// twincat-st xae-check"))
            nil)
      (declaration t
                   ((set ("FB_Shape") declaration
                         "// twincat-st xae-check\nFUNCTION_BLOCK FB_Shape\nVAR\n\tsides\t: INT;\nEND_VAR\n"))
                   nil)
      (method t
              ((create ("FB_Shape") "XaeCheckMethod" method)
               (set ("FB_Shape" "XaeCheckMethod") declaration
                    "METHOD XaeCheckMethod : BOOL\nVAR_INPUT\n\tx\t: INT;\nEND_VAR\n")
               (set ("FB_Shape" "XaeCheckMethod") body "XaeCheckMethod := x > 0;"))
              nil)
      (property t
                ((create ("FB_Shape") "XaeCheckProperty" property)
                 (set ("FB_Shape" "XaeCheckProperty") declaration
                      "PROPERTY XaeCheckProperty : INT\n")
                 (create ("FB_Shape" "XaeCheckProperty") "Get" get)
                 (set ("FB_Shape" "XaeCheckProperty" "Get") declaration "VAR\nEND_VAR\n")
                 (set ("FB_Shape" "XaeCheckProperty" "Get") body "XaeCheckProperty := 1;"))
                nil)
      (folder t
              ((create ("FB_Shape") "XaeCheckFolder" folder)
               (create ("FB_Shape") "XaeCheckFolded" method)
               (set ("FB_Shape" "XaeCheckFolded") declaration "METHOD XaeCheckFolded : BOOL\n")
               (set ("FB_Shape" "XaeCheckFolded") body "XaeCheckFolded := FALSE;"))
              ("XaeCheckFolded"))
      (delete t
              ((delete ("FB_Shape") "Grow"))
              ("XaeCheckFolded"))))))

(ert-deftest twincat-st-xae-test-delete-in-a-folder ()
  "A member in a folder is deleted from the folder's tree item."
  (should (equal (car (last (twincat-st-xae-test-steps "FB_Pump.TcPOU")))
                 '(delete t ((delete ("FB_Pump" "Api" "Commands") "Start"))
                          ("XaeCheckFolded")))))

(ert-deftest twincat-st-xae-test-what-applies ()
  "A GVL's declaration only; a FUNCTION's no members; an interface's no body."
  (should (equal (mapcar (lambda (step) (list (car step) (cadr step)))
                         (twincat-st-xae-test-steps "GVL_Demo.TcGVL"))
                 '((body nil) (declaration t) (method nil) (property nil)
                   (folder nil) (delete nil))))
  (should (equal (mapcar (lambda (step) (list (car step) (cadr step)))
                         (twincat-st-xae-test-steps "F_Twice.TcPOU"))
                 '((body t) (declaration t) (method nil) (property nil)
                   (folder nil) (delete nil))))
  (should (equal (mapcar (lambda (step) (list (car step) (cadr step)))
                         (twincat-st-xae-test-steps "FB_Tally.TcPOU"))
                 '((body t) (declaration t) (method t) (property t)
                   (folder t) (delete t))))
  (should (equal (mapcar (lambda (step) (list (car step) (cadr step)))
                         (twincat-st-xae-test-steps "I_Lamp.TcIO"))
                 '((body nil) (declaration t) (method t) (property t)
                   (folder t) (delete t)))))

(ert-deftest twincat-st-xae-test-interface-accessor-text-not-set ()
  "An interface property's Get is created, its text left to XAE."
  (should (equal (nth 3 (twincat-st-xae-test-steps "I_Lamp.TcIO"))
                 '(property t
                            ((create ("I_Lamp") "XaeCheckProperty" property)
                             (set ("I_Lamp" "XaeCheckProperty") declaration
                                  "PROPERTY XaeCheckProperty : INT\n")
                             (create ("I_Lamp" "XaeCheckProperty") "Get" get))
                            nil))))

(ert-deftest twincat-st-xae-test-steps-are-cumulative ()
  "Each edit's file is the one before it with that edit alone made."
  (let* ((original (twincat-st-test-bytes (twincat-st-test-fixture "FB_Shape.TcPOU")))
         (last (plist-get (car (last (twincat-st-xae-steps original))) :bytes))
         (view (twincat-st-view last)))
    (should (string-prefix-p "// twincat-st xae-check\nFUNCTION_BLOCK" view))
    (should (string-search "METHOD XaeCheckMethod" view))
    (should (string-search "PROPERTY XaeCheckProperty" view))
    (should (string-search "{folder 'XaeCheckFolder'}\nMETHOD XaeCheckFolded" view))
    (should-not (string-search "METHOD Grow" view))
    (should (string-suffix-p "// twincat-st xae-check\nEND_FUNCTION_BLOCK\n" view))))

(ert-deftest twincat-st-xae-test-steps-of-every-fixture ()
  "Every fixture gets its six steps, each edit written by the package."
  (dolist (fixture twincat-st-test-fixtures)
    (let ((steps (twincat-st-xae-steps
                  (twincat-st-test-bytes (twincat-st-test-fixture fixture)))))
      (should (equal (mapcar (lambda (step) (plist-get step :edit)) steps)
                     twincat-st-xae-edits))
      (dolist (step steps)
        (when (plist-get step :bytes)
          (should (plist-get step :ops)))))))

;;;; Refusals and the time limit

(defmacro twincat-st-xae-test-with-env (vars &rest body)
  "Run BODY with the environment variables VARS, ((NAME . VALUE)...), set.
The check's other variables are unset."
  (declare (indent 1))
  `(let ((process-environment
          (append (mapcar (lambda (var) (concat (car var) "=" (cdr var))) ,vars)
                  (cl-remove-if (lambda (entry) (string-prefix-p "TWINCAT_ST_XAE_" entry))
                                process-environment))))
     ,@body))

(defun twincat-st-xae-test-refusal (vars)
  "Return the message `twincat-st-xae-config' refuses with under VARS."
  (twincat-st-xae-test-with-env vars
    (condition-case err
        (progn (twincat-st-xae-config) nil)
      (user-error (cadr err)))))

(defmacro twincat-st-xae-test-with-project (dir &rest body)
  "Bind DIR to a temporary directory holding a .plcproj; run BODY."
  (declare (indent 1))
  `(let ((,dir (make-temp-file "twincat-st-xae-" t)))
     (unwind-protect
         (progn (with-temp-file (expand-file-name "Scratch.plcproj" ,dir)
                  (insert "<Project><PropertyGroup><Name>Scratch</Name></PropertyGroup></Project>"))
                ,@body)
       (delete-directory ,dir t))))

(ert-deftest twincat-st-xae-test-refuses-unconfigured ()
  "Each unset variable is named."
  (should (string-match-p "TWINCAT_ST_XAE_HOST"
                          (twincat-st-xae-test-refusal nil)))
  (should (string-match-p "TWINCAT_ST_XAE_SOLUTION"
                          (twincat-st-xae-test-refusal
                           '(("TWINCAT_ST_XAE_HOST" . "vm")
                             ("TWINCAT_ST_XAE_DIR" . "/tmp"))))))

(ert-deftest twincat-st-xae-test-refuses-a-directory-without-a-project ()
  "TWINCAT_ST_XAE_DIR must hold one .plcproj."
  (let ((dir (make-temp-file "twincat-st-xae-" t)))
    (unwind-protect
        (should (string-match-p "\\.plcproj"
                                (twincat-st-xae-test-refusal
                                 `(("TWINCAT_ST_XAE_HOST" . "vm")
                                   ("TWINCAT_ST_XAE_DIR" . ,dir)
                                   ("TWINCAT_ST_XAE_SOLUTION" . "C:\\x.sln")))))
      (delete-directory dir t))))

(ert-deftest twincat-st-xae-test-refuses-unreachable ()
  "An unreachable VM is refused, naming the host."
  (twincat-st-xae-test-with-project dir
    (let ((twincat-st-xae-ssh-program "false"))
      (should (string-match-p "vm.*unreachable\\|unreachable.*vm"
                              (twincat-st-xae-test-refusal
                               `(("TWINCAT_ST_XAE_HOST" . "vm")
                                 ("TWINCAT_ST_XAE_DIR" . ,dir)
                                 ("TWINCAT_ST_XAE_SOLUTION" . "C:\\x.sln"))))))))

(ert-deftest twincat-st-xae-test-configured ()
  "Configured and reachable: the settings, the project's name and file."
  (twincat-st-xae-test-with-project dir
    (let ((twincat-st-xae-ssh-program "true"))
      (twincat-st-xae-test-with-env `(("TWINCAT_ST_XAE_HOST" . "vm")
                                      ("TWINCAT_ST_XAE_DIR" . ,dir)
                                      ("TWINCAT_ST_XAE_SOLUTION" . "C:\\x.sln")
                                      ("TWINCAT_ST_XAE_TIMEOUT" . "60"))
        (let ((config (twincat-st-xae-config)))
          (should (equal (plist-get config :host) "vm"))
          (should (equal (plist-get config :solution) "C:\\x.sln"))
          (should (equal (plist-get config :project) "Scratch"))
          (should (equal (plist-get config :plcproj)
                         (expand-file-name "Scratch.plcproj" dir)))
          (should (equal (plist-get config :timeout) 60)))))))

(ert-deftest twincat-st-xae-test-time-limit ()
  "A command over its time limit is killed and reported as timed out."
  (let ((start (float-time)))
    (should (eq (car (twincat-st-xae--run "sleep" '("30") 1 #'ignore)) 'timeout))
    (should (< (- (float-time) start) 10)))
  (should (equal (twincat-st-xae--run "sh" '("-c" "echo one; echo two") 10 #'ignore)
                 '(0 . "one\ntwo\n"))))

(ert-deftest twincat-st-xae-test-xae-pid ()
  "XAE's process id is read from the driver's output."
  (should (equal (twincat-st-xae--xae-pid "== 1.0s starting\r\n##xae pid 4242\r\nmore\r\n")
                 "4242"))
  (should-not (twincat-st-xae--xae-pid "== 1.0s starting\r\n")))

;;;; Leaving the scratch project as it was found

(ert-deftest twincat-st-xae-test-restore ()
  "Added files and folders go, changed and deleted ones come back."
  (let ((dir (file-name-as-directory (make-temp-file "twincat-st-xae-" t))))
    (unwind-protect
        (progn
          (make-directory (concat dir "Objects"))
          (make-directory (concat dir "_Empty"))
          (twincat-st-xae--write (concat dir "P.plcproj") "a\r\nb")
          (twincat-st-xae--write (concat dir "Objects/A.TcPOU") "\357\273\277x")
          (let ((snapshot (twincat-st-xae--snapshot dir)))
            (twincat-st-xae--write (concat dir "P.plcproj") "changed")
            (delete-file (concat dir "Objects/A.TcPOU"))
            (delete-directory (concat dir "_Empty"))
            (make-directory (concat dir "XaeCheck/Deep") t)
            (twincat-st-xae--write (concat dir "XaeCheck/B.TcPOU") "b")
            (twincat-st-xae--write (concat dir "P.tmc") "c")
            (should (twincat-st-xae--restore dir snapshot))
            (should (equal (twincat-st-xae--read (concat dir "P.plcproj")) "a\r\nb"))
            (should (file-directory-p (concat dir "_Empty")))
            (should-not (file-exists-p (concat dir "XaeCheck")))
            (should-not (file-exists-p (concat dir "P.tmc")))))
      (delete-directory dir t))))

(ert-deftest twincat-st-xae-test-plcproj-registration ()
  "The copied files are registered in a folder of their own, in the file's line ends."
  (let ((file (make-temp-file "twincat-st-xae-" nil ".plcproj")))
    (unwind-protect
        (progn
          (twincat-st-xae--write file "<Project>\r\n  <ItemGroup />\r\n  <ProjectExtensions />\r\n</Project>")
          (should (equal (twincat-st-xae--plcproj-entry file '("FB_A.TcPOU"))
                         (concat "<Project>\r\n  <ItemGroup />\r\n"
                                 "  <ItemGroup>\r\n"
                                 "    <Compile Include=\"XaeCheck\\FB_A.TcPOU\">\r\n"
                                 "      <SubType>Code</SubType>\r\n"
                                 "    </Compile>\r\n"
                                 "    <Folder Include=\"XaeCheck\" />\r\n"
                                 "  </ItemGroup>\r\n"
                                 "  <ProjectExtensions />\r\n</Project>"))))
      (delete-file file))))

(provide 'twincat-st-xae-test)
;;; twincat-st-xae-test.el ends here
