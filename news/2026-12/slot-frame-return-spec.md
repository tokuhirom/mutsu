# Small methods with a return type run in the light method frame

A method whose body only does arithmetic, comparisons and calls on its parameters already ran
in mutsu's slot frame, a method frame without a per-call name table. A return type
(`--> Int`, `--> Node`, `--> Node:D`) used to keep such a method in the heavier frame. These
return types are now checked in the slot frame too, which makes such a call about 20% cheaper
(about 10,500 to 8,400 instructions for `method m($a --> Int) { ($a + 1).Int }`). Part of
#18267 (ADR-22636).
