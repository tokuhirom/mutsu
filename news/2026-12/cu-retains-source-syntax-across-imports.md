# The main program retains source syntax across imports

When a main program imports a module and has no parse-time `BEGIN`, its `$*CU`
now comes from the original parser tree. The import remains in that tree, so
CHECK code can inspect and rewrite the syntax parsed after it without running
a second parse or replaying slang answers. Parse-only tools remain
non-executing.
