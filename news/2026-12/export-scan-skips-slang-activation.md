# An export scan no longer starts a slang activation interpreter

When a program `use`s a module, the parser first scans that module's source to
predict what the `use` provides, and then loads the module at parse time
(ADR-17558). If the scanned module itself `use`d a slang, the scan's parse
activated that slang in the activation interpreter, a second interpreter on its
own thread. That happened even though the real load right after the scan
compiles the module in the program's interpreter and activates the slang there.

The scan now notes whether the importer's parse is about to load the module at
parse time. When it is, a slang `use` inside the scan's parse does nothing. The
loaded module provides its exports and its slang in process. Four `t/` files
that used to start the activation interpreter on a cold cache no longer do
(#17558).
