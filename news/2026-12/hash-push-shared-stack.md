# `Hash.push` keeps shared stacks flat

When a hash value already contains a stack created by duplicate `push` keys, reading that value
through `.values` can share the stack Array. A later `push` used to mistake the itemized Scalar
container for a non-Array and nest the whole prior stack as one element. `Hash.push` now dereferences
the existing hash element before selecting its copy-on-write path, preserving the flat stack while
keeping newly pushed arrays as individual elements. This fixes the failing assertion in
`Acme::Skynet`'s `t/chainlabel.t`.
