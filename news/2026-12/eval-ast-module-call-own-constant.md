# A loaded module's routine keeps its own constant on its first call

The first call of a loaded module's routine ran its typed (TRIR) body
without entering the module's compilation unit. Under `EVAL(... .AST)`, a
bare constant in that body then read the importer's same-named constant
(`ToplevelMarkersUnit::label()` answered `importer-label`). That first call
now takes the same entry as the cached calls after it, which enter the unit.
Qualified calls (`Mod::f`) are now name-cached inside an `EVAL` too (#22856).
