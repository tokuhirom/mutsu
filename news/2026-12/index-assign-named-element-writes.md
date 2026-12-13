# Subscript assignment stores through the element primitive, not the raw vector

The chained and named subscript stores in `src/vm/vm_var_assign_index_named.rs`
now write an Array element through two named entries of the value layer
instead of the node's raw element vector (ADR-19506, #21155):
`ArrayData::assign_elem` (`@a[$i] = $v`: through a `:=`-bound cell, else a store
with ADR-0049's `Nil` decay) and `ArrayData::bind_elem_cell` (a `:=` bind, which
takes the cell and so cannot put a raw `Nil` in an element). The file's raw-write
baseline drops from 23 to 4: two slot pointers a descent steps into and two binds
of a bare value, which keep their `Nil` on purpose.

One store skipped the decay: `my @a = 5; @a[0][0] = Nil` left `Nil` in `@a[0]`
(rakudo: `[Any]`). It decays now, as do a junction-index store
(`@a[1|2] = Nil`) and the `is Array` instance stores, which also record the
element as assigned.
