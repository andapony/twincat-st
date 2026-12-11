;;; twincat-st-test.el --- The round-trip seam  -*- lexical-binding: t; -*-

;;; Commentary:

;; The two pure functions: object file bytes -> ST view, and (view,
;; original bytes) -> new bytes or a refusal.  Every view and writer
;; rule is pinned here against hand-written fixtures.  Run with
;; `make check'.

;;; Code:

(require 'twincat-st-test-support
         (expand-file-name "twincat-st-test-support.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(ert-deftest twincat-st-test-view-of-declaration-only-objects ()
  "A DUT's or GVL's view is its declaration alone."
  (dolist (fixture twincat-st-test-declaration-fixtures)
    (should (equal (cons fixture
                         (twincat-st-view
                          (twincat-st-test-bytes (twincat-st-test-fixture fixture))))
                   (cons fixture
                         (twincat-st-test-text
                          (twincat-st-test-sibling fixture ".view")))))))

(ert-deftest twincat-st-test-unchanged-view-writes-identical-file ()
  "An unchanged view writes back the identical file."
  (dolist (fixture twincat-st-test-declaration-fixtures)
    (let ((bytes (twincat-st-test-bytes (twincat-st-test-fixture fixture))))
      (should (equal (cons fixture (twincat-st-write (twincat-st-view bytes) bytes))
                     (cons fixture bytes))))))

(ert-deftest twincat-st-test-edited-declaration-writes-expected-file ()
  "An edited declaration gives the exact hand-written expected file.
The file keeps its BOM, line ending and `TcPlcObject' line; the
changed declaration ends in one newline."
  (dolist (fixture twincat-st-test-declaration-fixtures)
    (let ((bytes (twincat-st-test-bytes (twincat-st-test-fixture fixture)))
          (view (twincat-st-test-text (twincat-st-test-sibling fixture ".edited.view"))))
      (should (equal (cons fixture (twincat-st-write view bytes))
                     (cons fixture (twincat-st-test-bytes
                                    (twincat-st-test-edited fixture))))))))

(ert-deftest twincat-st-test-trailing-newlines-are-not-a-change ()
  "A view differing only in trailing newlines writes back the identical file."
  (dolist (fixture twincat-st-test-declaration-fixtures)
    (let ((bytes (twincat-st-test-bytes (twincat-st-test-fixture fixture))))
      (dolist (view (list (string-trim-right (twincat-st-view bytes) "\n+")
                          (concat (twincat-st-view bytes) "\n\n")))
        (should (equal (cons fixture (twincat-st-write view bytes))
                       (cons fixture bytes)))))))

(ert-deftest twincat-st-test-cdata-end-in-declaration-is-split ()
  "A `]]>' typed into a declaration is stored split, as XAE stores it."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "GVL_Demo.TcGVL")))
         (view (string-replace "// Shared settings" "// Shared ]]> settings"
                               (twincat-st-view bytes)))
         (written (twincat-st-write view bytes)))
    (should (string-search
             "<Declaration><![CDATA[// Shared ]]]]><![CDATA[> settings for the demo\n"
             written))
    (should (equal (twincat-st-view written) view))))

(ert-deftest twincat-st-test-member-in-declaration-only-view-is-refused ()
  "A DUT or GVL has no members: a view giving it one is refused at that line."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "ST_Sample.TcDUT")))
         (view (concat (twincat-st-view bytes) "\nMETHOD Reset\nEND_METHOD\n"))
         (err (should-error (twincat-st-write view bytes) :type 'twincat-st-refused)))
    (should (equal (nth 1 err)
                   "Line 8: `METHOD Reset' has no place in a DUT, which holds a declaration alone"))
    (should (equal (nth 2 err) (1+ (string-search "METHOD" view))))))

(ert-deftest twincat-st-test-reserved-line-in-declaration-only-view-is-refused ()
  "A line only the view generates can't be written into a GVL."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "GVL_Limits.TcGVL")))
         (view (concat "{folder 'Api'}\n" (twincat-st-view bytes)))
         (err (should-error (twincat-st-write view bytes) :type 'twincat-st-refused)))
    (should (string-prefix-p "Line 1: `{folder 'Api'}'" (nth 1 err)))
    (should (equal (nth 2 err) 1))))

(ert-deftest twincat-st-test-unsupported-kind-is-signalled ()
  "Kinds not supported yet are signalled as such, not misread."
  (let ((bytes (encode-coding-string
                "﻿<?xml version=\"1.0\" encoding=\"utf-8\"?>
<TcPlcObject Version=\"1.1.0.1\">
  <POU Name=\"PRG_Idle\" Id=\"{00000000-0000-4000-8000-000000000000}\" SpecialFunc=\"None\">
    <Declaration><![CDATA[PROGRAM PRG_Idle]]></Declaration>
    <Implementation>
      <ST><![CDATA[]]></ST>
    </Implementation>
  </POU>
</TcPlcObject>" 'utf-8-unix)))
    (should (equal (cdr (should-error (twincat-st-view bytes)
                                      :type 'twincat-st-unsupported))
                   '(pou)))))

(ert-deftest twincat-st-test-non-object-file-is-unreadable ()
  "Bytes that aren't an object file are signalled as unreadable."
  (should-error (twincat-st-view "<?xml version=\"1.0\"?>\n<Project/>")
                :type 'twincat-st-unreadable)
  (should-error (twincat-st-view "not xml at all")
                :type 'twincat-st-unreadable))

(provide 'twincat-st-test)
;;; twincat-st-test.el ends here
