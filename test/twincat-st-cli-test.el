;;; twincat-st-cli-test.el --- The command-line seam  -*- lexical-binding: t; -*-

;;; Commentary:

;; The `twincat-st' script run as a process against fixtures: stdout,
;; stderr, exit status and the bytes written.  Only the command's own
;; behaviour -- arguments, stdin, exit codes -- is tested here; the
;; round trip itself is pinned in twincat-st-test.el.  Run with
;; `make check'.

;;; Code:

(require 'twincat-st-test-support
         (expand-file-name "twincat-st-test-support.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defconst twincat-st-cli-test-script
  (expand-file-name "bin/twincat-st" twincat-st-test-root)
  "The command under test.")

(defun twincat-st-cli-test-run (stdin &rest args)
  "Run the command with ARGS, STDIN a file name or nil.
Return (STATUS STDOUT STDERR), STDOUT as bytes, STDERR as text."
  (let ((stderr-file (make-temp-file "twincat-st-stderr-"))
        (process-environment (cons (concat "EMACS=" (expand-file-name
                                                     invocation-name
                                                     invocation-directory))
                                   process-environment)))
    (unwind-protect
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (let* ((coding-system-for-read 'no-conversion)
                 (status (apply #'call-process twincat-st-cli-test-script
                                (or stdin null-device) (list t stderr-file) nil
                                args)))
            (list status (buffer-string)
                  (with-temp-buffer
                    (insert-file-contents stderr-file)
                    (buffer-string)))))
      (delete-file stderr-file))))

(ert-deftest twincat-st-cli-test-show-prints-the-view ()
  "`show FILE' prints FILE's view and exits 0."
  (dolist (fixture twincat-st-test-fixtures)
    (should (equal (cons fixture
                         (twincat-st-cli-test-run
                          nil "show" (twincat-st-test-fixture fixture)))
                   (list fixture 0
                         (twincat-st-test-bytes
                          (twincat-st-test-sibling fixture ".view"))
                         "")))))

(ert-deftest twincat-st-cli-test-write-rewrites-from-stdin ()
  "`write FILE' rewrites FILE from the view on stdin and exits 0."
  (dolist (fixture twincat-st-test-fixtures)
    (twincat-st-test-with-temp-copy file fixture
      (should (equal (car (twincat-st-cli-test-run
                           (twincat-st-test-sibling fixture ".edited.view")
                           "write" file))
                     0))
      (should (equal (cons fixture (twincat-st-test-bytes file))
                     (cons fixture (twincat-st-test-bytes
                                    (twincat-st-test-edited fixture))))))))

(ert-deftest twincat-st-cli-test-write-applies-structural-edits ()
  "`write FILE' adds, deletes and moves members as the view on stdin says."
  (dolist (edit twincat-st-test-structural-edits)
    (pcase-let ((`(,view-file ,expected) (twincat-st-test-structural-files edit)))
      (twincat-st-test-with-temp-copy file (car edit)
        (should (equal (car (twincat-st-cli-test-run view-file "write" file)) 0))
        (should (equal (cons edit (twincat-st-test-mask-guids
                                   (twincat-st-test-bytes file)
                                   (twincat-st-test-bytes
                                    (twincat-st-test-fixture (car edit)))))
                       (cons edit (twincat-st-test-bytes expected))))))))

(ert-deftest twincat-st-cli-test-write-unchanged-view-leaves-file-identical ()
  "Writing back the view `show' printed leaves the file identical."
  (twincat-st-test-with-temp-copy file "E_Colour.TcDUT"
    (should (equal (car (twincat-st-cli-test-run
                         (twincat-st-test-sibling "E_Colour.TcDUT" ".view")
                         "write" file))
                   0))
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes (twincat-st-test-fixture "E_Colour.TcDUT"))))))

(ert-deftest twincat-st-cli-test-unmappable-view-is-refused ()
  "An unmappable view exits non-zero with the reason and writes nothing."
  (twincat-st-test-with-temp-copy file "ST_Sample.TcDUT"
    (let ((view (make-temp-file "twincat-st-view-" nil ".st"
                                "TYPE ST_Sample :\nEND_TYPE\nEND_METHOD\n")))
      (unwind-protect
          (pcase-let ((`(,status ,stdout ,stderr)
                       (twincat-st-cli-test-run view "write" file)))
            (should-not (equal status 0))
            (should (equal stdout ""))
            (should (string-match-p "Line 3: `END_METHOD'" stderr))
            (should (string-match-p (regexp-quote file) stderr)))
        (delete-file view)))
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes (twincat-st-test-fixture "ST_Sample.TcDUT"))))))

(ert-deftest twincat-st-cli-test-unbalanced-method-is-refused ()
  "A method without its `END_METHOD' exits non-zero and writes nothing."
  (twincat-st-test-with-temp-copy file "FB_Valve.TcPOU"
    (let ((view (make-temp-file
                 "twincat-st-view-" nil ".st"
                 (string-replace "open := FALSE;\nEND_METHOD\n" "open := FALSE;\n"
                                 (twincat-st-test-text
                                  (twincat-st-test-sibling "FB_Valve.TcPOU" ".view"))))))
      (unwind-protect
          (pcase-let ((`(,status ,stdout ,stderr)
                       (twincat-st-cli-test-run view "write" file)))
            (should-not (equal status 0))
            (should (equal stdout ""))
            (should (string-match-p "Line 10: `METHOD Close' has no `END_METHOD'" stderr)))
        (delete-file view)))
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes (twincat-st-test-fixture "FB_Valve.TcPOU"))))))

(ert-deftest twincat-st-cli-test-bad-arguments-are-refused ()
  "Bad arguments exit non-zero with a message and touch no file."
  (twincat-st-test-with-temp-copy file "GVL_Demo.TcGVL"
    (dolist (args (list nil
                        '("show")
                        '("write")
                        (list "frobnicate" file)
                        (list "show" file "extra")
                        (list "write" file "extra")
                        (list "show" (concat file ".missing"))
                        (list "write" (concat file ".missing"))))
      (pcase-let ((`(,status ,stdout ,stderr)
                   (apply #'twincat-st-cli-test-run
                          (twincat-st-test-sibling "GVL_Demo.TcGVL" ".edited.view")
                          args)))
        (should-not (equal (cons args status) (cons args 0)))
        (should (equal (cons args stdout) (cons args "")))
        (should (string-match-p "twincat-st" stderr))))
    (should (equal (twincat-st-test-bytes file)
                   (twincat-st-test-bytes (twincat-st-test-fixture "GVL_Demo.TcGVL"))))
    (should-not (file-exists-p (concat file ".missing")))))

(ert-deftest twincat-st-cli-test-file-not-an-object-file-is-refused ()
  "A file that isn't a supported object file exits non-zero, untouched."
  (let ((file (make-temp-file "twincat-st-notxml-" nil ".TcDUT" "plain text\n")))
    (unwind-protect
        (progn
          (dolist (command '("show" "write"))
            (pcase-let ((`(,status ,stdout ,stderr)
                         (twincat-st-cli-test-run
                          (twincat-st-test-fixture "GVL_Demo.view") command file)))
              (should-not (equal status 0))
              (should (equal stdout ""))
              (should (string-match-p (regexp-quote file) stderr))))
          (should (equal (twincat-st-test-bytes file) "plain text\n")))
      (delete-file file))))

(provide 'twincat-st-cli-test)
;;; twincat-st-cli-test.el ends here
