# twincat-st

Edit TwinCAT 3 PLC object files (`.TcPOU`, `.TcDUT`, `.TcGVL`,
`.TcIO`) in Emacs as plain Structured Text, with the XML hidden and
rewritten on save so that TwinCAT XAE cannot tell another tool was
used.  The specification is the issue
[Spec: twincat-st](https://github.com/andapony/twincat-st/issues/1); every
behaviour in it was decided on purpose, and links the ticket that holds
the reasoning.  Its tickets are its sub-issues.  The repository holds no
copy of the spec or of work state: issues do.

## Layout and loading

Elisp only, Emacs 31, no dependencies outside Emacs.  The checkout is
symlinked into emacs.d's `user-lisp/`, which Emacs 31 byte-compiles,
scrapes for `;;;###autoload` cookies and adds to `load-path`: give each
command an autoload cookie.  Settings for this package belong in
emacs.d's `init.el`/`private.el`, not here.

The core is two pure functions -- object file bytes to ST view, and
(view, original bytes) to new bytes or a refusal.  The major mode, the
file machinery and the `twincat-st` command are built on them and add
no conversion logic of their own.

## Conventions

- Prefix every global identifier `twincat-st-` (internal ones
  `twincat-st--`).
- **Faces**: Emacs's standard faces only -- define no faces and no
  colours, so Modus and any other theme style everything.  A new face
  only after discussion.
- Work on bytes: read and write object files with `no-conversion`;
  never let a coding system touch a BOM or a line ending.
- An unchanged view must write back the identical file.  Every change
  to the writer is checked against that.

## Tests

`make check` runs ERT over the synthetic fixtures in `test/fixtures/`,
and over the real corpus wherever `TWINCAT_ST_CORPUS` names it
(colon-separated directories).  `make xae-check` runs the XAE
round-trip check on the VM, on demand and before a release.

**Never commit a Cetos object file, or quote one in a test, fixture,
log or commit message.**  This repository is public; the corpus
(athanor, PLC-Template, Skid-VirtualCommissioning) is company code.
Fixtures are written by hand.  Corpus failures name the file and
section only.

## Agent skills

### Issue tracker

Issues live in GitHub Issues on `andapony/twincat-st`, via the `gh` CLI. See `docs/agents/issue-tracker.md`.

### Triage labels

The five default triage labels, each named for its role. See `docs/agents/triage-labels.md`.

### Domain docs

Single-context: one `GLOSSARY.md` and `docs/adr/` at the repo root. See `docs/agents/domain.md`.
