# A bound slice re-bound to another `@` variable still writes through

A whole-array assignment to a bound slice (`my @s := @a[1, 2]; @s = 8, 9`)
writes through the slice's element cells into `@a`. Once the slice was bound
on to another variable (`my @t := @s`), both slots held the shared cell instead
of the slice, and the write-through test asked only about a bare array. So
`@t = 3, 4`, and from then on `@s = ...` too, replaced the slot's contents and
left `@a` unchanged. `is_bound_array_slice_holder` and
`store_through_bound_slice` now look through the cell to the slice it holds
(#20699).
