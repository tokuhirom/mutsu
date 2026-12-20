# Cheaper list method calls in scalars and typed pointy-block parameters

A zero-argument built-in call on a `List` or `Array` held in a scalar
(`$l.tail`, `$pair-list.elems`) now answers from the call site's memoized
method-table row in front of the `CallMethodMut` preamble, as calls on `@`
locals and inert scalars already did. A native array's order-keeping methods
still answer the native array type.

The light closure call (no frame, no env overlay) now admits two more shapes:

- a placeholder block calling such a method on its parameters
  (`{ $^a.tail <=> $^b.tail }`), when the site's row answers for the argument;
- pointy blocks whose parameters are typed `Str`, `Int` or `Num`
  (`-> Str $a, Str $b { 1 }`), when each argument is exactly a plain value of
  that type. Subclasses, allomorphs, a `Bool` for `Int`, type objects and
  Junctions still take the general binder.

Anton's Grid-graph shortest path (60x60, ADR-22739 S4 work) drops from 5.715G
to 5.601G instructions (-2.0%).
