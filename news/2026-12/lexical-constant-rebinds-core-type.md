# A lexical constant that rebinds a core type name constrains signatures in its scope

Inside a block that declares `my constant Int = Str`, `sub g(Int $x)` and
`sub f($a --> Int)` still constrained to the core `Int`, so `g("y")` died and
`g(42)` was accepted. The rebinding now reaches every routine declared in the
block, including ones hoisted ahead of the constant and ones called from a
closure, and a routine outside the block keeps the core type (#21605).
