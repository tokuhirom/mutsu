# An EVAL of computed text runs what follows it once

In a scope that declares a `sub`, `('he' ~ 'lper()').EVAL` ran the code after
the call as part of the call, and the program could end with "index out of
bounds".
