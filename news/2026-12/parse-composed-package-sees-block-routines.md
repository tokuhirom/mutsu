# A slang-declared package in a block sees the block's operators

A package whose body runs a declarator slang action composes when the parser closes it
(ADR-19959). Its methods were then compiled outside every scope of the unit. A method missed what an
enclosing block declares, such as a `sub infix:«>»` that shadows the core operator: `* > 100`
inside an EEL `pattern` called the core `>`. EEL's `t/28-index-runtime.t` lost a test to this.

When the unit runs and adopts such a package, its methods now take the bodies the unit's own compile
compiled in place, in the block's scope, and close over the current frame. They keep their identity,
so what a slang's action did to them stays. The code a production builds at parse time also lowers
with the operators the scopes around it declare.
