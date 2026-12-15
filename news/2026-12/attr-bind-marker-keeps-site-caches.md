# Binding a private attribute to a value no longer turns off its instance's attribute caches

`$!x := VALUE` records, on the instance, that the attribute stopped being a
writable container (so `nqp::isrwcont($!x)` answers False). The record is an
`__mutsu_bound_attr::x` entry outside the class layout's declared slots, and
every per-site attribute cache (the `$!x` read and write sites, the accessor
lane, method kernels, slot frames) refused an instance with any key outside
its slots, because an undeclared attribute could outrank a slot's key. The
marker never can, so one bind switched all of those caches off for the rest of
the instance's life.

`AttrMap::has_undeclared` now ignores the marker. On a method that reads a
private attribute the class bound in a setter, a call went from 7.5k to 2.3k
instructions (the same as when the attribute is assigned instead of bound);
iterator classes written the nqp way, such as ParaSeq's, bind their buffers
like this (#22274).
