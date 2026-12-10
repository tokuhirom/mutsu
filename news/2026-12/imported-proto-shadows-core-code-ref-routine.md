# An imported proto shadows a core routine like `combinations`

A module's exported `proto combinations` (or `pick`, `head` and the other core
routines mutsu answers through its core-code-ref table) now shadows the core
routine in the importer, as on rakudo. Those names are not in the builtin-name
list, so the call through the imported code value took the builtin funnel
(`call_function`), whose native arm ran before any user candidate was looked
at, and the fallback's shadow test skipped them too.

List::Utils' `t/08-combinations.t` got core Lists instead of the module's
Arrays; every List::Utils test file now matches rakudo.
