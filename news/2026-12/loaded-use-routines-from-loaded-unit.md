# A loaded `use` takes its routines from the loaded module alone

When the parse loads a `use`d module, the importer's parse now registers only
the routines the loaded module says the `use` imports. It no longer also
registers the routine names the static scan of the module's source guessed.
A measurement over every `t/` file that uses a non-core module found that
the scan never supplied a real routine the loaded module missed. Its extra
names were scan artifacts (the declarator word before a name, a word from a
comment) or names the module does not export to that `use` (a `my sub`, a
name exported only under another tag). An operator a `sub EXPORT` binds from
a routine of its own keeps its precedence, now read from that routine
(ADR-17558 §7.26, #17558).
