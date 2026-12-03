# A module's packages compose when its parser closes them

A package of a module's own compile now composes when the parser closes its body, if a declarator
slang's action ran inside it. The program's own parse already did this (ADR-19959 slice 2); a
module's compile now does too (slice 4). The package registers under the module's package, so a
`unit module M;` declares `M::Name`.

A module's declarator slang (Qwiratry's `aggsub`, a `collector`-style package declarator) is
therefore hosted in process, like the program's. It no longer starts the activation interpreter or
needs the module's run-time replay. Only an `EVAL`'s declarator slang still does.

A package with a header (`is export`, `:ver<..>`) did not trigger the compose before, in the
program or in a module: the trigger now looks inside the header wrapper.

Such a module's parse has effects that a precompilation cache hit would skip: the slang's actions,
and the live type objects of the packages it composed. A module whose parse ran a declarator action
therefore caches neither its AST nor its bytecode (ADR-19959 §2.6). A module that only loads such a
module stays cacheable.
