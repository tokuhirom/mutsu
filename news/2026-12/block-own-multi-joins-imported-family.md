# A block's own `multi` joins the family its `use` imported

Take a block that imports a multi family and also declares a `multi` of that name itself:

```raku
multi sub g(Num $a) { "outer" }
{ use M; multi sub g(Rat $a) { "block" }; g(1e0) }
```

This used to dispatch over every candidate the registry held, so the enclosing unit's `g(Num)` still answered inside the block. In rakudo the import is the module's family (its proto), the block's `multi` adds to it, and the enclosing family is hidden.

The import now binds the module's candidates and the block's own in the block's lexical import set, as one dispatcher (ADR-8751 stage 2). That covers a user operator family too. Calls in the block dispatch over those candidates only, and so does a closure created in the block after the block exits. A routine written outside the block still sees the outer family. A block with no import still extends the outer family, as before.
