# An EVAL without `use` or Pod skips the module search paths and the Pod scan

Each string `EVAL` handed its parser the full list of module search paths and scanned its
source line by line for Pod blocks, even when the source could not load a module or hold Pod.
A source that spells no compile-time code (no `use`, `need`, `require`, `BEGIN`, ...) now
skips the paths, and a source without `=` skips the Pod scan. The parser also no longer copies
each expression statement to check whether it is a `do`-wrapped declaration.

Part of the EVAL fixed-cost work of #22586 (ADR-22586 D5).
