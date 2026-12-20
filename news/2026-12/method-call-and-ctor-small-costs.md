# Cheaper method calls and constructions of classes with scalar `is default`

Two fixed costs found while profiling Text::CSV (the File-imports benchmark)
are gone.

Every method call asked whether the body declares a routine of its own by
walking all of the body's opcodes, about 3,200 instructions per call on
Text::CSV's methods. The answer depends on the body alone, so it is now
computed once per body and remembered.

Constructing an instance of a class whose only `is default(...)` attributes
are scalars (`has Bool $.flag is default(False)`) still ran the pass that
tags `@`/`%` attributes with their element defaults, and that pass cloned
every attribute definition of the class. The construction plan now enables
the pass only when an `@` or `%` attribute actually carries a default.
`.new` on such a class went from about 10,500 to 6,800 instructions.
