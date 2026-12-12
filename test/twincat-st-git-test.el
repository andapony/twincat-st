;;; twincat-st-git-test.el --- ST diffs from git  -*- lexical-binding: t; -*-

;;; Commentary:

;; `twincat-st show' as a git textconv: a scratch repository set up
;; exactly as the README recommends -- its `.gitattributes' lines and
;; its `git config' line, read from README.md itself -- shows ST, not
;; XML, in `git diff'.  The repository's config is local only; the
;; user's global and system git config are kept out.  Run with
;; `make check'.

;;; Code:

(require 'twincat-st-test-support
         (expand-file-name "twincat-st-test-support.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun twincat-st-git-test-readme-recommendations ()
  "Return (ATTRIBUTES . TEXTCONV) as the README recommends them.
ATTRIBUTES is the list of `.gitattributes' lines, TEXTCONV the value
the `git config' line gives `diff.twincat-st.textconv'."
  (with-temp-buffer
    (insert (twincat-st-test-text
             (expand-file-name "README.md" twincat-st-test-root)))
    (goto-char (point-min))
    (re-search-forward "^## Recommended for TwinCAT repositories$")
    (let (attributes textconv)
      (while (re-search-forward "^    \\(\\*\\..*\\)$" nil t)
        (push (match-string 1) attributes))
      (goto-char (point-min))
      (re-search-forward
       "^    git config --global diff\\.twincat-st\\.textconv \"\\([^\"]+\\)\"$")
      (setq textconv (match-string 1))
      (cons (nreverse attributes) textconv))))

(defun twincat-st-git-test-git (dir &rest args)
  "Run git with ARGS in DIR; return its output, signalling on failure.
`git diff' exiting 1 (files differ, under `--no-index') is not failure."
  (let ((default-directory (file-name-as-directory dir)))
    (with-temp-buffer
      (let ((status (apply #'call-process "git" nil t nil args)))
        (unless (or (equal status 0)
                    (and (equal status 1) (equal (car args) "diff")))
          (error "git %S failed (%s): %s" args status (buffer-string)))
        (buffer-string)))))

(defun twincat-st-git-test-changes (diff)
  "Return the changed lines of DIFF, its `-', `+' and `\\' lines.
File headers are left out."
  (seq-filter (lambda (line)
                (string-match-p "\\`\\(?:[-+]\\([^-+]\\|\\'\\)\\|\\\\\\)" line))
              (split-string diff "\n")))

(defmacro twincat-st-git-test-with-repo (var &rest body)
  "Bind VAR to a scratch git repository set up as the README says; run BODY.
Global and system git config are ignored; the command is found on
PATH, as the README's config line expects."
  (declare (indent 1))
  `(let* ((,var (make-temp-file "twincat-st-git-" t))
          (recommended (twincat-st-git-test-readme-recommendations))
          (process-environment
           (append
            (list "GIT_CONFIG_GLOBAL=/dev/null"
                  "GIT_CONFIG_NOSYSTEM=1"
                  (concat "EMACS=" (expand-file-name invocation-name
                                                     invocation-directory))
                  (concat "PATH=" (expand-file-name "bin" twincat-st-test-root)
                          path-separator (getenv "PATH")))
            process-environment)))
     (unwind-protect
         (progn
           (twincat-st-git-test-git ,var "init" "--quiet")
           (twincat-st-git-test-git ,var "config" "--local" "user.name" "Test")
           (twincat-st-git-test-git ,var "config" "--local" "user.email"
                                    "test@example.invalid")
           (twincat-st-git-test-git ,var "config" "--local"
                                    "diff.twincat-st.textconv" (cdr recommended))
           (with-temp-file (expand-file-name ".gitattributes" ,var)
             (insert (mapconcat (lambda (line) (concat line "\n"))
                                (car recommended) "")))
           ,@body)
       (delete-directory ,var t))))

(ert-deftest twincat-st-git-test-readme-recommends-every-object-extension ()
  "The README gives every object extension `diff=twincat-st' and CRLF."
  (let ((attributes (car (twincat-st-git-test-readme-recommendations))))
    (dolist (ext '("TcPOU" "TcDUT" "TcGVL" "TcIO"))
      (should (member (format "*.%s" ext) (mapcar (lambda (l) (car (split-string l)))
                                                  attributes)))
      (let ((line (seq-find (lambda (l) (string-prefix-p (format "*.%s " ext) l))
                            attributes)))
        (should (string-match-p "\\_<diff=twincat-st\\_>" line))
        (should (string-match-p "\\_<text\\_>" line))
        (should (string-match-p "\\_<eol=crlf\\_>" line))))))

(ert-deftest twincat-st-git-test-diff-shows-st ()
  "`git diff' of an edited object file shows ST lines, not XML."
  (dolist (fixture twincat-st-test-declaration-fixtures)
    (twincat-st-git-test-with-repo repo
      (let ((file (expand-file-name fixture repo)))
        (copy-file (twincat-st-test-fixture fixture) file)
        (twincat-st-git-test-git repo "add" "--all")
        (twincat-st-git-test-git repo "commit" "--quiet" "-m" "Fixture")
        (copy-file (twincat-st-test-edited fixture) file t)
        (let ((diff (twincat-st-git-test-changes
                     (twincat-st-git-test-git repo "diff" "--no-color" "-U0"))))
          ;; The same lines git shows for the two views themselves ...
          (should (equal (cons fixture diff)
                         (cons fixture
                               (twincat-st-git-test-changes
                                (twincat-st-git-test-git
                                 repo "diff" "--no-color" "-U0" "--no-index"
                                 (twincat-st-test-sibling fixture ".view")
                                 (twincat-st-test-sibling fixture ".edited.view"))))))
          ;; ... and none of the XML around them.
          (should diff)
          (dolist (line diff)
            (should-not (string-match-p "<\\|CDATA" line))))))))

(provide 'twincat-st-git-test)
;;; twincat-st-git-test.el ends here
