# Specializing tier: the leftist heap's merge runs compiled

ADR-22739 stage S3, second slice. Compiled bodies of the specializing tier
now take the ops the leftist-heap fixture's `!merge-nodes` was declined on:

- a typed parameter returned as is (`ReadonlyParamCellTyped`), a no-op while
  the type does not itemize its parameters;
- the rw-argument marker of a method call (`$h.m($n.value)`), a no-op while
  no method in the program binds a positional to its caller's container;
- a class name (`Node`), as the site's type-object memo answers it;
- `.defined` of a code object, a plain value, `Nil` or a core type object;
- a call of a code value with plain arguments (`$!test($a, $b)`), as the
  interpreter's `CallOnValue` makes it;
- an accessor whose value is a list, read through the accessor lane;
- a method call whose arguments are lists, or whose argument types differ
  from the ones its call site cached (a recursive call that passes a type
  object where it passed an instance), through the plain-method lane's plans.

The leftist-heap fixture (`benchmarks/spec-tier/leftist-heap.raku 2000`) went
from 4.71G to 4.03G instructions (-14%). Its `!has-priority` still runs on a
frame: a `Mu $a` parameter holding a list is itemized, which a compiled body
does not model yet, and `!make-node` waits for `Type.new(:named)`.
