# A parse-time `use` reads the types a module made visible from the module

The facts a parse-time `use` reads from the module it loaded now include its
types: every global type the load registered (the module's own classes,
roles, packages, grammars, enums and subsets, and its dependencies'), and the
bare name of each type it exports under the `use`'s tags. The bare names come
from the same routine the run-time import uses to copy them, so the two
cannot disagree. `MUTSU_TRACE=scan` now also names every type the static scan
of the module's source supplies that the loaded module does not, and every
type the load made visible that the scan missed: the measurement ADR-17558's
plan uses before a compiling parse stops scanning module sources (#17558).
