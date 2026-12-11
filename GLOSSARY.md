# twincat-st

Editing TwinCAT 3 PLC objects as plain Structured Text, with the XML
that TwinCAT XAE stores them in kept out of sight.

## Objects and their text

**Object file**:
One TwinCAT PLC object as XAE stores it: a POU, DUT, GVL or
interface, with its methods and properties, in XML.  Tasks and project
files are not object files.
_Avoid_: TcPOU (one kind among several), source file

**Section**:
One piece of an object file's code: the declaration or the body of
the object, of a method, of a property, or of one of a property's
accessors.
_Avoid_: block, part, CDATA

**ST view**:
An object file shown as plain Structured Text alone -- its
declarations and bodies, methods and properties in turn -- with
nothing of the XML left to see.
_Avoid_: export, text form, mirror

**Round trip**:
Showing an object file as its ST view and writing the view back.  An
unchanged view writes back the identical file; a changed one writes
only what changed, so nothing shows another tool was used.
_Avoid_: sync, conversion
