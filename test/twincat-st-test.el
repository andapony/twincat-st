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

(ert-deftest twincat-st-test-view-of-each-fixture ()
  "Each fixture's view is the hand-written one.
A DUT's or GVL's view is its declaration alone; a POU's is its
declaration, its body and a generated closing line."
  (dolist (fixture twincat-st-test-fixtures)
    (should (equal (cons fixture
                         (twincat-st-view
                          (twincat-st-test-bytes (twincat-st-test-fixture fixture))))
                   (cons fixture
                         (twincat-st-test-text
                          (twincat-st-test-sibling fixture ".view")))))))

(ert-deftest twincat-st-test-unchanged-view-writes-identical-file ()
  "An unchanged view writes back the identical file."
  (dolist (fixture twincat-st-test-fixtures)
    (let ((bytes (twincat-st-test-bytes (twincat-st-test-fixture fixture))))
      (should (equal (cons fixture (twincat-st-write (twincat-st-view bytes) bytes))
                     (cons fixture bytes))))))

(ert-deftest twincat-st-test-edited-declaration-writes-expected-file ()
  "An edited declaration gives the exact hand-written expected file.
The file keeps its BOM, line ending and `TcPlcObject' line; a
changed declaration ends in one newline, a changed body in none."
  (dolist (fixture twincat-st-test-fixtures)
    (let ((bytes (twincat-st-test-bytes (twincat-st-test-fixture fixture)))
          (view (twincat-st-test-text (twincat-st-test-sibling fixture ".edited.view"))))
      (should (equal (cons fixture (twincat-st-write view bytes))
                     (cons fixture (twincat-st-test-bytes
                                    (twincat-st-test-edited fixture))))))))

(ert-deftest twincat-st-test-trailing-newlines-are-not-a-change ()
  "A view differing only in trailing newlines writes back the identical file."
  (dolist (fixture twincat-st-test-fixtures)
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

(defun twincat-st-test-pou (declaration body &optional more)
  "Return the bytes of a LF object file holding a POU.
DECLARATION and BODY are its sections' CDATA text, MORE any XML
lines to put after its `Implementation'."
  (encode-coding-string
   (concat "﻿<?xml version=\"1.0\" encoding=\"utf-8\"?>
<TcPlcObject Version=\"1.1.0.1\">
  <POU Name=\"P\" Id=\"{00000000-0000-4000-8000-000000000000}\" SpecialFunc=\"None\">
    <Declaration><![CDATA[" declaration "]]></Declaration>
    <Implementation>
      <ST><![CDATA[" body "]]></ST>
    </Implementation>
" (or more "") "  </POU>
</TcPlcObject>")
   'utf-8-unix))

(ert-deftest twincat-st-test-body-marker-only-where-the-rule-splits-wrongly ()
  "`(*@ body *)' separates declaration and body only where the rule fails.
The rule: the declaration runs through its last `END_VAR', or its
header line when it has none."
  (pcase-dolist (`(,declaration ,body ,view)
                 '(;; The rule finds the boundary: no marker.
                   ("PROGRAM P\n" "" "PROGRAM P\nEND_PROGRAM\n")
                   ("PROGRAM P" "x := 1;" "PROGRAM P\nx := 1;\nEND_PROGRAM\n")
                   ("FUNCTION_BLOCK P\nVAR\nEND_VAR\n" "(* x *)\ny();"
                    "FUNCTION_BLOCK P\nVAR\nEND_VAR\n(* x *)\ny();\nEND_FUNCTION_BLOCK\n")
                   ;; A comment after the header, no VAR block.
                   ("PROGRAM P\n(* waits\n   forever *)\n" ""
                    "PROGRAM P\n(* waits\n   forever *)\n(*@ body *)\nEND_PROGRAM\n")
                   ;; A body line the rule takes for the declaration's end.
                   ("FUNCTION P : INT\nVAR_INPUT\nEND_VAR" "(* was:\nEND_VAR\n*)\nP := 1;"
                    "FUNCTION P : INT\nVAR_INPUT\nEND_VAR\n(*@ body *)\n(* was:\nEND_VAR\n*)\nP := 1;\nEND_FUNCTION\n")))
    (let ((bytes (twincat-st-test-pou declaration body)))
      (should (equal (twincat-st-view bytes) view))
      (should (equal (twincat-st-write view bytes) bytes)))))

(ert-deftest twincat-st-test-body-marker-decides-the-split ()
  "Moving the marker moves lines between declaration and body."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "F_Twice.TcPOU")))
         (view (string-replace "// returns 2 * n\n(*@ body *)\n"
                               "(*@ body *)\n// returns 2 * n\n"
                               (twincat-st-view bytes))))
    (should (equal (twincat-st-write view bytes)
                   (string-replace
                    "END_VAR\n// returns 2 * n\n]]></Declaration>"
                    "END_VAR\n]]></Declaration>"
                    (string-replace "<ST><![CDATA[F_Twice"
                                    "<ST><![CDATA[// returns 2 * n\nF_Twice"
                                    bytes))))))

(ert-deftest twincat-st-test-changed-declaration-keeps-every-line-ids-block ()
  "Only a changed body loses its `LineIds' block."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "FB_Tally.TcPOU")))
         (view (string-replace "\tn\t: INT;" "\tn\t: DINT;" (twincat-st-view bytes))))
    (should (equal (twincat-st-write view bytes)
                   (string-replace "\tn\t: INT;" "\tn\t: DINT;" bytes)))))

(ert-deftest twincat-st-test-closing-line-is-generated ()
  "The closing line is the view's: it never reaches the XML.
A view without it, with text after it, or with another one is refused."
  (let ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "FB_Blinker.TcPOU"))))
    (pcase-dolist (`(,view ,message ,at)
                   '(("FUNCTION_BLOCK FB_Blinker\nx();\n"
                      "Line 2: the view must end with `END_FUNCTION_BLOCK'" "x();")
                     ("FUNCTION_BLOCK FB_Blinker\nx();\nEND_FUNCTION_BLOCK\ny();\n"
                      "Line 4: the view must end with `END_FUNCTION_BLOCK'" "y();")
                     ("FUNCTION_BLOCK FB_Blinker\nx();\nEND_PROGRAM\n"
                      "Line 3: the view must end with `END_FUNCTION_BLOCK'" "END_PROGRAM")
                     ("FUNCTION_BLOCK FB_Blinker\nEND_FUNCTION_BLOCK\nx();\nEND_FUNCTION_BLOCK\n"
                      "Line 2: `END_FUNCTION_BLOCK' is a line the view generates" "END_FUNCTION_BLOCK")
                     ("FUNCTION_BLOCK FB_Blinker\n(*@ body *)\nx();\n(*@ body *)\nEND_FUNCTION_BLOCK\n"
                      "Line 4: `(*@ body *)' may appear only once" "(*@ body *)\nEND")
                     ("x();\nEND_FUNCTION_BLOCK\n"
                      "Line 1: no FUNCTION_BLOCK, PROGRAM or FUNCTION header" "x();")))
      (let ((err (should-error (twincat-st-write view bytes) :type 'twincat-st-refused)))
        (should (equal (cons view (nth 1 err)) (cons view message)))
        (should (equal (cons view (nth 2 err))
                       (cons view (1+ (string-search at view)))))))))

(ert-deftest twincat-st-test-member-in-memberless-pou-view-is-refused ()
  "Members aren't supported yet: one typed into a POU's view is refused."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "FB_Tally.TcPOU")))
         (view (string-replace "END_VAR\n" "END_VAR\n\nMETHOD Clear\nEND_METHOD\n\n"
                               (twincat-st-view bytes)))
         (err (should-error (twincat-st-write view bytes) :type 'twincat-st-refused)))
    (should (equal (nth 2 err) (1+ (string-search "METHOD Clear" view))))))

(ert-deftest twincat-st-test-unsupported-kind-is-signalled ()
  "Kinds not supported yet are signalled as such, not misread."
  (let ((bytes (twincat-st-test-pou
                "FUNCTION_BLOCK P" ""
                "    <Method Name=\"Wait\" Id=\"{00000000-0000-4000-8000-000000000001}\">
      <Declaration><![CDATA[METHOD Wait]]></Declaration>
      <Implementation>
        <ST><![CDATA[]]></ST>
      </Implementation>
    </Method>
")))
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
