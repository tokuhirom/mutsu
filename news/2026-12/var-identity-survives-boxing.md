# A variable's `.VAR` identity survives its boxing

`$a.VAR.WHICH` changed when an escaping closure that writes `$a` was created
after the first `.VAR` (#21433). The slot was boxed into a shared cell at the
closure's creation, and the reflection's id moved from the per-frame counter
to the cell's address. After `$a := $b`, `$a.VAR` also named the binding cell
in front of `$b`'s container instead of that container. Rakudo keeps one
container for the variable's whole life.

ADR-21433 fixes both:

- **D1.** A slot that a `.VAR` in its own frame reflects, and that a closure
  of that frame cell-ifies anyway, is now boxed at its declaration. The
  compiler intersects the reflected slots with the slots the closures
  resolved, in the needs-cell analysis.
- **D2.** The `.VAR` reflection peels a binding cell to the container it holds
  (`var_reflection_cell_id`, `var_reflection_container`). The per-frame
  reflection cache revalidates on that id.

`.VAR.name` after a rebind (`$b`) and a value-bound `my $x := 5; $x.VAR`
(the value itself) are unchanged. The same drift after an `EVAL` boxes a
caller lexical at run time remains, tracked as #22042.
