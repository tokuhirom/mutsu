# An exported sub is not replaced by a same-named sub of a class named like the module

A module file `IConv.pm6` declares `class IConv` with a native `sub iconv` in
its body, and also an exported unit-level `sub iconv`. `use IConv` imported
the class body's `sub iconv` instead of the exported one, so `iconv($buf,
:from, :to)` died in NativeCall's arity check. The import now takes the
routine that the export actually names.
