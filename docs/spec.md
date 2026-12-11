# twincat-st: specification

Edit TwinCAT 3 PLC object files in Emacs as plain Structured Text,
with the XML hidden and rewritten on save, so that TwinCAT XAE cannot
tell another tool was used.  Agents get the same through a
command-line entry point.

Every decision here was made on the wayfinder map
[Edit TwinCAT object files as plain Structured Text in Emacs](https://github.com/andapony/emacs.d/issues/57);
each section links the ticket that holds its reasoning and evidence.

## Terms

- **Object file**: one TwinCAT PLC object as XAE stores it -- a POU
  (`.TcPOU`), DUT (`.TcDUT`), GVL (`.TcGVL`) or interface (`.TcIO`,
  root element `<Itf>`) -- with its methods and properties, in XML.
  Tasks (`.TcTTO`) and project files (`.plcproj`, `.tsproj`) are not
  object files.
- **ST view**: an object file shown as plain Structured Text alone.
- **Section**: one CDATA block of an object file -- a `Declaration` or
  an `Implementation/ST` -- of the object, a method, a property or an
  accessor (`Get`/`Set`).
- **Round trip**: showing an object file as its ST view and writing the
  view back.

## Scope

In: POU, DUT, GVL and ITF object files whose implementations are ST
(the only kind in the corpus); editing sections; adding, removing and
renaming methods, properties, accessors and folders; an ST major mode;
a command-line entry point.

Out: creating or deleting object files and the `.plcproj` edits that
go with them (a later effort); tasks and project files; LSP,
compilation and type checking; xref between objects (wanted, as the
next effort); changing any repository's `.gitattributes`.

## 1. The ST view

Decided in [The ST view's format](https://github.com/andapony/emacs.d/issues/61).

The view has the standard IEC shape:

```
{attribute 'no_explicit_call' := 'x'}
FUNCTION_BLOCK FB_Synth
VAR
	count	: INT;	// a counter
END_VAR

{folder 'Grp'}
{attribute 'hide'}
METHOD Alpha : BOOL
VAR_INPUT
	x	: INT;
END_VAR
Alpha := x > 0;
END_METHOD

PROPERTY Level : INT
GET
VAR
END_VAR
Level := count;
END_GET
END_PROPERTY

count := count + 1;
END_FUNCTION_BLOCK
```

1. **Order**: the object's declaration, then its members in file order,
   then the object's body, then a generated `END_FUNCTION_BLOCK`,
   `END_PROGRAM`, `END_FUNCTION` or `END_INTERFACE`.  A DUT or GVL is
   its declaration alone.
2. **Members**: a method is its declaration, its body (none in an
   interface) and a generated `END_METHOD`.  A property is its
   declaration, then for each accessor `GET` or `SET`, the accessor's
   declaration and body, and `END_GET` or `END_SET`, then
   `END_PROPERTY`.
3. **Declaration and body**: a declaration runs through its last
   `END_VAR` (`END_TYPE` in a DUT), or through its header line when it
   has no `VAR` block; the body follows.  Where that rule would split a
   declaration from its body wrongly -- typically a declaration ending
   in a comment -- and only there, the line `(*@ body *)` separates
   them.  (12 of 282 corpus files, 23 sections.)
4. **Folders**: a member in a folder has one line `{folder 'A\B'}`
   above it (above any pragmas), which becomes `FolderPath="A\B\"`.  No
   line, no folder.
5. **GUIDs are hidden**; members are matched to the XML by name.  A
   rename in the view is a delete and an add: the member gets a fresh
   GUID, and callers are not refactored (XAE's own rename keeps the GUID
   and refactors callers).
6. **Reserved lines**: the generated `END_METHOD`, `END_PROPERTY`,
   `GET`/`SET`, `END_GET`/`END_SET`, the closing `END_…`, `{folder
   '…'}` and `(*@ body *)` never reach the XML.
7. **Whitespace**: one blank line separates the declaration, each
   member and the body; it belongs to the view.  A section's trailing
   newlines are not carried by the view.
8. **Refusal**: a view that cannot be mapped back (an unbalanced
   `METHOD`/`END_METHOD`, say) is refused, pointing at the problem;
   nothing is ever written half-converted.

The prototype that settled this, and its corpus check (282/282 files
read back), is on the emacs.d branch `prototype/st-view-format`.

## 2. Writing an object file back

Decided in [How an edited file follows XAE's serialization](https://github.com/andapony/emacs.d/issues/65),
from what XAE was observed to write in
[What XAE writes in an object file](https://github.com/andapony/emacs.d/issues/59) and
[Have XAE edit and save objects on the VM](https://github.com/andapony/emacs.d/issues/64).

The writer takes the view and the file's original bytes and rewrites
only what changed, copying every other byte.

1. **An unchanged view writes back the identical file.**  An unchanged
   section keeps its original bytes: a section is unchanged when its
   text equals the original's with trailing newlines ignored.
2. **Line endings: the file's own.**  Edited text is converted to the
   file's line ending.  (XAE writes CRLF throughout, but reads LF.)
3. **Changed or new sections**: a declaration ends with one newline, a
   body with none.  Text is otherwise stored verbatim; `]]>` inside
   code is split as `]]]]><![CDATA[>`.
4. **Member order follows the view**: existing members stay put; a new
   member goes where it was typed.  No re-sorting.
5. **The `<TcPlcObject …>` line is never touched**: `ProductVersion` is
   never added, dropped or updated.  The BOM and XML declaration are
   kept.
6. **`LineIds`**: the block of each body that changes is dropped; every
   other block is kept.
7. **New members and folders are written as XAE writes them**: a fresh
   lowercase braced v4 GUID (one more per accessor); XAE's attribute
   order (`Name`, `Id`, `FolderPath`); `FolderPath="A\B\"`;
   `<![CDATA[]]>` for an empty body; two-space indentation per level
   outside CDATA; a missing `Folder` element created with its own GUID,
   nested under its parent and among its sibling folders in name order,
   self-closing when it has no subfolders.  Emptied folders are kept.
   A deleted member's element is removed, nothing else.
8. **Opaque XML is preserved**: anything not described here (for
   example `ObjectProperties`, seen only in task files) is copied
   untouched.

## 3. The major mode

Decided in [The ST major mode](https://github.com/andapony/emacs.d/issues/63).

`twincat-st-mode` is hand-written, derived from `prog-mode`, with
regexp font-lock and SMIE indentation.  (Not tree-sitter: the available
grammar ships ABI 15, which Emacs 31.1 cannot load, and fails on
TwinCAT idioms in about half the corpus.)

**Faces**: Emacs's standard faces only -- the package defines no faces
and no colours, so Modus (and any theme) styles everything.  Matching
is case-insensitive.

| Class | Face |
|---|---|
| structure, modifiers, control flow, `END_…` | `font-lock-keyword-face` |
| `AND`, `OR`, `XOR`, `NOT`, `MOD`, `AND_THEN`, `OR_ELSE` | `font-lock-operator-face` |
| elementary and declared types; `ARRAY … OF`, `POINTER TO`, `REFERENCE TO` | `font-lock-type-face` |
| the object's and each member's name where defined | `font-lock-function-name-face` |
| variables being declared in `VAR` blocks | `font-lock-variable-name-face` |
| `THIS`, `SUPER`, `__ISVALIDREF`, `__NEW`, `__DELETE`, `ADR`, `SIZEOF`, `REF=` | `font-lock-builtin-face` |
| `TRUE`, `FALSE`, typed and time literals (`T#5S`, `16#FF`, `INT#5`) | `font-lock-constant-face` |
| numbers | `font-lock-number-face` |
| calls | `font-lock-function-call-face` |
| `{attribute …}` pragmas | `font-lock-preprocessor-face` |
| strings; `//` and **nested** `(* *)` comments | the syntax table |
| the view's reserved lines (§1.6) | `shadow`, over any keyword face |
| `(*@ body *)` | `font-lock-comment-delimiter-face` |

Three `font-lock-maximum-decoration` levels: (1) keywords, comments,
strings; (2) + types, constants, pragmas; (3) + names, variables,
calls, built-ins.

**Indentation** follows the corpus: `indent-tabs-mode` t, `tab-width`
4, one tab per level, the top level and member bodies at column 0, no
alignment inside `VAR` blocks.

**Navigation**: imenu (the object and each member), outline folding by
member, `which-function`.

The mode is also used for plain `.st` files.

## 4. Emacs's file machinery

Decided in [How the ST view fits Emacs's file machinery](https://github.com/andapony/emacs.d/issues/67).

1. **Visiting**: `.TcPOU`, `.TcDUT`, `.TcGVL` and `.TcIO` open in
   `twincat-st-mode` through `auto-mode-alist`.  Like `archive-mode`,
   the mode keeps the file's raw bytes buffer-locally and replaces the
   buffer text with the view.
2. **Saving** goes through `write-contents-functions`: the writer (§2)
   merges the view with the raw bytes and writes the result with
   `no-conversion` itself.  It calls `backup-buffer` itself, since a
   write hook bypasses Emacs's backup step.  A refused save writes
   nothing, leaves the buffer modified, and moves point to the problem
   with a message.
3. **After a save** the buffer is re-rendered from the written file
   with `replace-buffer-contents`, keeping point, marks and undo, so it
   always equals a fresh visit.
4. **Auto-save** holds the view's text, never XML; `recover-this-file`
   restores that text over raw bytes read from the file on disk.
5. **Backups** are copies of the XML file as it was before the first
   save, in Emacs's usual place.
6. **External changes**: the usual `verify-visited-file-modtime` prompt;
   `revert-buffer` and `auto-revert-mode` re-render from the new XML.
7. **Raw XML**: `twincat-st-visit-xml` opens the file read-only in
   `nxml-mode`.
8. **Diffs**: XML by default.  `setup` sets
   `diff.twincat-st.textconv = twincat-st show` in the global git
   config; a repository that opts in with `*.TcPOU diff=twincat-st`
   (and the other extensions) in its own `.gitattributes` gets ST diffs
   in Magit, vc and `git diff`.
9. **Line numbers from XML searches** (`rg`, `grep`, compilation) land
   approximately in the view; no mapping in this version.

## 5. Package, entry points and installation

Decided in [Where the conversion and the package live](https://github.com/andapony/emacs.d/issues/62).

1. **Elisp only**, Emacs 31.  The core is two pure functions: object
   file bytes → view, and (view, original bytes) → new bytes or a
   refusal.  Everything else is built on them.
2. **This repository**, public, prefix `twincat-st-`.  No dependency
   on athanor or any other Cetos repository.
3. **Installation** (by the `setup` repo's `emacs_user_lisp_repos`):
   cloned beside emacs.d on each machine (`~/projects/twincat-st`, or
   `~/cetos/twincat-st` on the work machine, so it is inside every
   agent container that edits TwinCAT files) and symlinked into
   emacs.d's `user-lisp/`.  Settings, if any, in `init.el`/`private.el`
   under `rjd/`.
4. **Command line**, for agents and git: a `twincat-st` script on
   `PATH`, running `emacs -Q --batch -L <repo> -l twincat-st`:
   - `twincat-st show FILE` prints the view;
   - `twincat-st write FILE < VIEW` rewrites FILE from the view, or
     exits non-zero with the reason, writing nothing.
5. **Documentation** recommends, for every TwinCAT repository,
   `*.TcPOU text eol=crlf` (and `.TcDUT`, `.TcGVL`, `.TcIO`, `.TcTTO`,
   `.plcproj`, `.tsproj`) in `.gitattributes`, as
   Skid-VirtualCommissioning has, so XAE's CRLF saves don't rewrite
   whole files in diffs; and the opt-in `diff=twincat-st`.

## 6. Tests

Decided in [How the round-trip suites run](https://github.com/andapony/emacs.d/issues/66).

1. **Synthetic fixtures** in the repository, one small hand-written
   object file per feature: LF and CRLF; BOM; `LineIds`;
   `ProductVersion`; nested and empty folders; a property with
   `Get`/`Set`; ITF, DUT, GVL; a `]]>` split; pragmas; a declaration
   needing `(*@ body *)`; sections with and without a final newline;
   unsorted members.  ERT tests of two kinds: **byte-identity** (an
   unchanged view writes back the identical file) and **edit** (a given
   change to the view gives a hand-written expected file, per §2).
   **No Cetos object file is ever committed.**
2. **Corpus suite**: byte-identity and section read-back over every
   object file under the colon-separated directories in
   `TWINCAT_ST_CORPUS`; skipped when unset.  Failures name the file and
   section and never quote content.
3. **`make check`** runs both, on every change.  **CI** (GitHub
   Actions, Emacs 31) runs it with fixtures only.
4. **`make xae-check`**, on demand and before each tagged release:
   copies the fixtures and any named corpus files into a scratch
   project on the XAE VM's share, makes per file the edits a view can
   make (change a body; change a declaration; add a method; add a
   property with `Get`; add a member in a new folder; delete a member),
   has XAE set the same section texts through the Automation Interface
   (which makes XAE rewrite the file at once), and compares.  **Pass**:
   equal modulo line endings (normalised to LF), member order (both
   sorted case-insensitively), the `ProductVersion` attribute and
   `LineIds` blocks (both removed); new members matched by name with
   GUIDs masked; interface accessors excluded (the Automation Interface
   cannot set their text).  Configured by `TWINCAT_ST_XAE_HOST` (SSH
   alias), `TWINCAT_ST_XAE_DIR` (scratch project inside the VM's share)
   and `TWINCAT_ST_XAE_SOLUTION` (its solution on the VM).  The driver
   comes from emacs.d's branch `research/xae-save-behaviour`
   (`docs/research/xae-save-behaviour/`).

## Facts the design rests on

From [Have XAE edit and save objects on the VM](https://github.com/andapony/emacs.d/issues/64)
(XAE 3.1.4026.28) and the corpus (athanor `controls/`, PLC-Template,
Skid-VirtualCommissioning; 282 object files):

- Every object file starts with a UTF-8 BOM, `<?xml version="1.0"
  encoding="utf-8"?>`, and `<TcPlcObject Version="1.1.0.1"…>`; two-space
  indentation outside CDATA; no newline after `</TcPlcObject>`.  No
  file mixes line endings.
- XAE rewrites a whole object file whenever any section is set, even to
  unchanged text, and only that file: CRLF throughout, members
  re-sorted case-insensitively, `ProductVersion` per the project's
  `WriteProductVersion`, in-file `LineIds` dropped where "Separate
  LineIDs" is on; CDATA otherwise verbatim (trailing whitespace and
  blank lines kept).
- XAE reads LF files, unsorted members, `FolderPath` on properties (POU
  and ITF), and stale `LineIds` without complaint.
