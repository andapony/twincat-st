# twincat-st

Edit TwinCAT 3 PLC object files in Emacs as plain Structured Text.

Visiting a `.TcPOU`, `.TcDUT`, `.TcGVL` or `.TcIO` file shows its ST
alone: the declaration, each method and property, the body.  Saving
rewrites only what you changed in the XML, copying every other byte,
so TwinCAT XAE sees a file it could have written itself.

**Status: in progress.**  Every object kind round-trips -- DUTs,
GVLs, POUs and interfaces, with their methods and properties.
Typing a member into the view adds it, with a fresh GUID, as XAE would;
deleting it removes it; a `{folder 'A\B'}` line above it moves it, creating
the folders it names.  See [Spec: twincat-st](https://github.com/andapony/twincat-st/issues/1).

## Command line

    twincat-st show FILE          print FILE's ST view
    twincat-st write FILE < VIEW  rewrite FILE from a view

`write` refuses, writing nothing, when the view can't be mapped back.

## Recommended for TwinCAT repositories

In `.gitattributes`, so XAE's CRLF saves don't show as whole-file
changes, and diffs read as ST:

    *.TcPOU  text eol=crlf diff=twincat-st
    *.TcDUT  text eol=crlf diff=twincat-st
    *.TcGVL  text eol=crlf diff=twincat-st
    *.TcIO   text eol=crlf diff=twincat-st
    *.TcTTO  text eol=crlf
    *.plcproj text eol=crlf
    *.tsproj text eol=crlf

with, once per machine and with `bin/twincat-st` on your `PATH`:

    git config --global diff.twincat-st.textconv "twincat-st show"

## Checking against XAE

`make check` runs the tests.  `make xae-check` proves the writer against
TwinCAT XAE itself on a Windows VM, on demand and before a release: per
object file it makes six edits through the package, has XAE make the
same through its Automation Interface, and compares the files.  It needs
`TWINCAT_ST_XAE_HOST` (ssh alias), `TWINCAT_ST_XAE_DIR` (a scratch PLC
project in the share the VM sees) and `TWINCAT_ST_XAE_SOLUTION` (its
solution, as a path on the VM); `TWINCAT_ST_XAE_FILES` adds object files
to the fixtures.  See `xae/twincat-st-xae.el`.
