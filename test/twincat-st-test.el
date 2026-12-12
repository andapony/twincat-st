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

(ert-deftest twincat-st-test-structural-edits-write-expected-files ()
  "Adding, deleting, renaming, moving and reordering members and accessors.
Each edit writes the exact expected file -- new members and folders as
XAE writes them, with fresh v4 GUIDs, every other byte copied -- which
reads back as the edited view."
  (dolist (edit twincat-st-test-structural-edits)
    (pcase-let* ((`(,view-file ,expected) (twincat-st-test-structural-files edit))
                 (bytes (twincat-st-test-bytes (twincat-st-test-fixture (car edit))))
                 (view (twincat-st-test-text view-file))
                 (written (twincat-st-write view bytes)))
      (should (equal (cons edit (twincat-st-test-mask-guids written bytes))
                     (cons edit (twincat-st-test-bytes expected))))
      (should (equal (cons edit (twincat-st-view written)) (cons edit view))))))

(ert-deftest twincat-st-test-re-added-member-drops-stale-line-ids ()
  "A member or accessor added under a name a `LineIds' block holds drops it.
The block was left over from a deleted one: the body under that name
changed, and the debugger must not be misled by its counts."
  (pcase-dolist (`(,fixture ,views ,expected) twincat-st-test-save-sequences)
    (let* ((original (twincat-st-test-bytes (twincat-st-test-fixture fixture)))
           (bytes original))
      (dolist (view views)
        (setq bytes (twincat-st-write (twincat-st-test-text (twincat-st-test-fixture view))
                                      bytes)))
      (should (equal (cons views (twincat-st-test-mask-guids bytes original))
                     (cons views (twincat-st-test-bytes
                                  (twincat-st-test-fixture expected))))))))

(ert-deftest twincat-st-test-fresh-guids-differ-from-the-files ()
  "A new member's GUID is fresh: none of the file's, none twice."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "FB_Shape.TcPOU")))
         (view (string-replace "END_FUNCTION_BLOCK"
                               (concat (mapconcat (lambda (n) (format "METHOD M%d\nEND_METHOD\n\n" n))
                                                  (number-sequence 1 50))
                                       "END_FUNCTION_BLOCK")
                               (twincat-st-view bytes))))
    (twincat-st-test-mask-guids (twincat-st-write view bytes) bytes)))

(ert-deftest twincat-st-test-edited-method-keeps-its-folder ()
  "A method's `{folder}' line matching its `FolderPath' writes nothing of it.
Editing the method's body rewrites that body alone."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "FB_Pump.TcPOU")))
         (view (string-replace "running := FALSE;" "running := FALSE;\nspeed := 0.0;"
                               (twincat-st-view bytes))))
    (should (string-search "{folder 'Api\\Commands'}\nMETHOD PUBLIC Stop\n" view))
    (should (equal (twincat-st-write view bytes)
                   (string-replace "<![CDATA[running := FALSE;]]>"
                                   "<![CDATA[running := FALSE;\nspeed := 0.0;]]>"
                                   bytes)))))

(ert-deftest twincat-st-test-blank-lines-between-methods-are-the-views ()
  "The blank line before each member and before the body is the view's.
Without them the view still maps back; a further blank line is text."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "FB_Valve.TcPOU")))
         (view (twincat-st-view bytes)))
    (should (equal (twincat-st-write (string-replace "\n\n" "\n" view) bytes) bytes))
    (should (equal (twincat-st-write (string-replace "END_METHOD\n\nMETHOD Close"
                                                     "END_METHOD\n\n\nMETHOD Close"
                                                     view)
                                     bytes)
                   (string-replace "<Declaration><![CDATA[METHOD Close"
                                   "<Declaration><![CDATA[\r\nMETHOD Close"
                                   bytes)))))

(ert-deftest twincat-st-test-unmappable-method-view-is-refused ()
  "A view whose members can't be mapped back is refused at the problem.
Unbalanced `METHOD'/`END_METHOD', stray generated lines, two members
of one name, a `{folder}' line naming no folder XAE could hold."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture "FB_Pump.TcPOU")))
         (original (twincat-st-view bytes))
         (ramp "{folder 'Internal'}\nMETHOD PRIVATE Ramp : REAL\nVAR_INPUT\n\ttarget\t: REAL;\nEND_VAR\nVAR\n\tstep\t: REAL := 0.5;\nEND_VAR\nRamp := MIN(speed + step, target);\nEND_METHOD\n\n"))
    (pcase-dolist (`(,from ,to ,message ,at)
                   `(("Start := TRUE;\nEND_METHOD\n" "Start := TRUE;\n"
                      "Line 9: `METHOD PUBLIC Start : BOOL' has no `END_METHOD'"
                      "METHOD PUBLIC Start")
                     ("target);\nEND_METHOD\n" "target);\n"
                      "Line 24: `METHOD PRIVATE Ramp : REAL' has no `END_METHOD'"
                      "METHOD PRIVATE Ramp")
                     ("END_IF\n" "END_IF\nEND_METHOD\n"
                      "Line 37: `END_METHOD' closes no `METHOD'"
                      "END_METHOD\nEND_FUNCTION_BLOCK")
                     ("FALSE;\nEND_METHOD\n" "FALSE;\nEND_METHOD\nEND_METHOD\n"
                      "Line 22: `END_METHOD' closes no `METHOD'"
                      "END_METHOD\n\n{folder 'Internal'}")
                     ("running := FALSE;\n" "GET\nrunning := FALSE;\n"
                      "Line 20: `GET' is a line the view generates"
                      "GET\n")
                     ("{folder 'Api\\Commands'}\n{attribute 'hide'}\n"
                      "{attribute 'hide'}\n{folder 'Api\\Commands'}\n"
                      "Line 8: `{folder 'Api\\Commands'}' belongs directly above a member, above its pragmas"
                      "{folder 'Api\\Commands'}\nMETHOD PUBLIC Start")
                     ("END_VAR\nRamp :=" "END_VAR\n(*@ body *)\n(*@ body *)\nRamp :="
                      "Line 32: `(*@ body *)' may appear only once"
                      "(*@ body *)\nRamp")
                     ("END_VAR\n\n{folder 'Api" "END_VAR\n(*@ body *)\n\n{folder 'Api"
                      "Line 6: `(*@ body *)' is a line the view generates"
                      "(*@ body *)")
                     ("METHOD PUBLIC Stop" "METHOD"
                      "Line 19: `METHOD' names no method"
                      "METHOD\nrunning")
                     ("METHOD PUBLIC Stop" "METHOD PUBLIC Start"
                      "Line 19: a second method `Start'"
                      "METHOD PUBLIC Start\n")
                     ("END_METHOD\n\nIF running"
                      "END_METHOD\n\nMETHOD Peek\nEND_METHOD\n\nMETHOD PEEK\nEND_METHOD\n\nIF running"
                      "Line 37: a second method `PEEK'"
                      "METHOD PEEK")
                     (,ramp ,(concat "PROPERTY Stop : INT\nEND_PROPERTY\n\n" ramp)
                      "Line 23: a second property `Stop'"
                      "PROPERTY Stop")
                     ("{folder 'Internal'}" "{folder ''}"
                      "Line 23: `{folder ''}' names no folder"
                      "{folder ''}")
                     ("{folder 'Internal'}" "{folder 'Internal\\'}"
                      "Line 23: `{folder 'Internal\\'}' names a folder with no name"
                      "{folder 'Internal")
                     ("{folder 'Internal'}" "{folder 'In<ternal'}"
                      "Line 23: `{folder 'In<ternal'}' names a folder with a `<', `>', `&' or `\"'"
                      "{folder 'In<")))
      (should (string-search from original))
      (let* ((view (string-replace from to original))
             (err (should-error (twincat-st-write view bytes) :type 'twincat-st-refused)))
        (should (equal (cons to (nth 1 err)) (cons to message)))
        (should (equal (cons to (nth 2 err))
                       (cons to (1+ (string-search at view)))))))))

(ert-deftest twincat-st-test-edited-property-and-accessor-declarations ()
  "A property's or accessor's changed declaration rewrites that section alone.
It ends in one newline, in the file's line ending; no `LineIds' block
goes, as no body changed."
  (let* ((lamp (twincat-st-test-bytes (twincat-st-test-fixture "FB_Lamp.TcPOU")))
         (itf (twincat-st-test-bytes (twincat-st-test-fixture "I_Lamp.TcIO")))
         (dim-set "<Set Name=\"Set\" Id=\"{c3f0a278-94b5-46d7-a2e3-5e6f708192a3}\">
        <Declaration><![CDATA[VAR\n")
         (switch-set "<Set Name=\"Set\" Id=\"{5c89db11-2d4e-4f60-8b1c-e7f8091a2b3c}\">\r
        <Declaration><![CDATA[VAR\r\n"))
    (pcase-dolist (`(,bytes ,from ,to ,old ,new)
                   `((,lamp "PROPERTY PUBLIC Level : INT\n" "PROPERTY PUBLIC Level : DINT\n"
                            "<![CDATA[PROPERTY PUBLIC Level : INT]]>"
                            "<![CDATA[PROPERTY PUBLIC Level : DINT\n]]>")
                     (,lamp "SET\nVAR\nEND_VAR\nbrightness" "SET\nVAR\n\tclamped\t: BOOL;\nEND_VAR\nbrightness"
                            ,dim-set ,(concat dim-set "\tclamped\t: BOOL;\n"))
                     (,itf "PROPERTY Level : INT\n" "PROPERTY Level : LINT\n"
                           "<![CDATA[PROPERTY Level : INT]]>"
                           "<![CDATA[PROPERTY Level : LINT\r\n]]>")
                     (,itf "SET\nVAR\n" "SET\nVAR\n\tlocked\t: BOOL;\n"
                           ,switch-set ,(concat switch-set "\tlocked\t: BOOL;\r\n"))))
      (let ((view (twincat-st-view bytes)))
        (should (equal (cl-count-if #'identity (list (string-search from view)
                                                     (string-search old bytes)))
                       2))
        (should (equal (cons to (twincat-st-write (string-replace from to view) bytes))
                       (cons to (string-replace old new bytes))))))))

(ert-deftest twincat-st-test-interface-without-members ()
  "An interface without members is its declaration and `END_INTERFACE'."
  (let ((bytes (encode-coding-string
                "﻿<?xml version=\"1.0\" encoding=\"utf-8\"?>
<TcPlcObject Version=\"1.1.0.1\">
  <Itf Name=\"I_Empty\" Id=\"{00000000-0000-4000-8000-000000000000}\">
    <Declaration><![CDATA[INTERFACE I_Empty
// nothing yet
]]></Declaration>
  </Itf>
</TcPlcObject>"
                'utf-8-unix)))
    (should (equal (twincat-st-view bytes)
                   "INTERFACE I_Empty\n// nothing yet\nEND_INTERFACE\n"))
    (should (equal (twincat-st-write (twincat-st-view bytes) bytes) bytes))))

(defun twincat-st-test-refusals (fixture cases)
  "Check that FIXTURE's view, edited per CASES, is refused as each says.
Each case is (FROM TO MESSAGE AT): replacing FROM with TO in the view
is refused with MESSAGE at the first occurrence of AT."
  (let* ((bytes (twincat-st-test-bytes (twincat-st-test-fixture fixture)))
         (original (twincat-st-view bytes)))
    (pcase-dolist (`(,from ,to ,message ,at) cases)
      (should (string-search from original))
      (let* ((view (string-replace from to original))
             (err (should-error (twincat-st-write view bytes) :type 'twincat-st-refused)))
        (should (equal (cons to (nth 1 err)) (cons to message)))
        (should (equal (cons to (nth 2 err))
                       (cons to (1+ (string-search at view)))))))))

(ert-deftest twincat-st-test-unmappable-property-view-is-refused ()
  "A view whose properties can't be mapped back is refused at the problem.
Unbalanced `PROPERTY'/`END_PROPERTY' or `GET'/`END_GET', stray lines,
a second accessor of one kind, a member changing kind."
  (progn
    (twincat-st-test-refusals
     "FB_Lamp.TcPOU"
     `(("Level := brightness;\nEND_GET\n" "Level := brightness;\n"
        "Line 8: `GET' has no `END_GET'" "GET\nVAR\nEND_VAR\nLevel")
       ("Level := brightness;\nEND_GET\n" "Level := brightness;\nEND_SET\n"
        "Line 12: `END_SET' closes no `SET'" "END_SET")
       ("END_GET\nEND_PROPERTY\n\nPROPERTY Switch" "END_GET\n\nPROPERTY Switch"
        "Line 7: `PROPERTY PUBLIC Level : INT' has no `END_PROPERTY'" "PROPERTY PUBLIC Level")
       ("END_IF\n" "END_IF\nEND_GET\n"
        "Line 47: `END_GET' closes no `GET'" "END_GET\nEND_FUNCTION_BLOCK")
       ("lit := NOT lit;\n" "lit := NOT lit;\nEND_PROPERTY\n"
        "Line 42: `END_PROPERTY' closes no `PROPERTY'" "END_PROPERTY\nEND_METHOD")
       ("Dim := 100 - brightness;\nEND_GET\n" "Dim := 100 - brightness;\nEND_GET\nx();\n"
        "Line 33: `x();' is outside `GET' and `SET' in property `Dim'" "x();")
       ("PROPERTY PUBLIC Level : INT\n" "PROPERTY PUBLIC Level : INT\n(*@ body *)\n"
        "Line 8: `(*@ body *)' is a line the view generates" "(*@ body *)\nGET")
       ("Level := brightness;\nEND_GET\n" "Level := brightness;\nEND_GET\nGET\nx();\nEND_GET\n"
        "Line 13: a second `GET' in property `Level'" "GET\nx();")
       ("PROPERTY Switch : BOOL\nSET\nVAR\nEND_VAR\n// TRUE turns the lamp on\n(*@ body *)\nlit := Switch;\nEND_SET\nEND_PROPERTY\n"
        "METHOD Switch\nEND_METHOD\n"
        "Line 15: `Switch' is a property in the file, not a method" "METHOD Switch")))))

(ert-deftest twincat-st-test-unmappable-interface-view-is-refused ()
  "An interface has no bodies: body text or a marker in its view is refused."
  (twincat-st-test-refusals
   "I_Lamp.TcIO"
   '(("END_SET\nEND_PROPERTY\n" "END_SET\nEND_PROPERTY\n\nx();\n"
      "Line 28: `x();' belongs to no member: an interface has no body" "x();")
     ("\tquietly\t: BOOL;\nEND_VAR\n" "\tquietly\t: BOOL;\nEND_VAR\n(*@ body *)\n"
      "Line 7: `(*@ body *)' is a line the view generates" "(*@ body *)")
     ("END_INTERFACE\n" "END_PROGRAM\n"
      "Line 27: the view must end with `END_INTERFACE'" "END_PROGRAM")
     ("INTERFACE I_Lamp" "FUNCTION_BLOCK I_Lamp"
      "Line 1: no INTERFACE header" "FUNCTION_BLOCK"))))

(ert-deftest twincat-st-test-unsupported-kind-is-signalled ()
  "Kinds not supported yet are signalled as such, not misread."
  (let ((action (twincat-st-test-pou
                 "FUNCTION_BLOCK P" ""
                 "    <Action Name=\"Tick\" Id=\"{00000000-0000-4000-8000-000000000001}\">
      <Implementation>
        <ST><![CDATA[x := x + 1;]]></ST>
      </Implementation>
    </Action>
")))
    (should (equal (cdr (should-error (twincat-st-view action)
                                      :type 'twincat-st-unsupported))
                   '(pou)))
    (should (equal (cdr (should-error (twincat-st-write "" action)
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
