# A top-level `use` imports when the parser reaches it

A `use` of the program's top level was loaded at parse time (ADR-17558) but
not imported until the program ran. Code that runs during the parse could not
see the imported routines: a parse-time `BEGIN` worked around that by
re-running the imports it needed, and a slang action that compiles part of the
program could not.

The import now happens at parse time too, as rakudo imports at BEGIN time
(ADR-17558 §7.19). It stays the program's own: its routines bind into the
program unit's lexical import set, so module code never resolves a bare name
to an import of its importer, and what it adds to the env is hidden while
modules load and dropped when the parse ends.

This also lays groundwork for hosting declarator slangs in process (ADR-19959):
a package whose body ran a declarator action can compose when the parser closes
it, and an in-process package declarator binds the lexicals its action
imported. Declarator slangs stay on the activation interpreter until code their
actions compile at parse time reaches the enclosing block's variables.
