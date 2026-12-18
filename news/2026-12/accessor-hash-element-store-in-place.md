# `$obj.attr<k> = v` stores in place without the general write-through path

An element store through an accessor, such as `$node.children{$k} = $child`,
compiles to a call of the internal write-through builtin
`__mutsu_index_assign_method_lvalue`. Each store paid two costs:

- the general function-call dispatch, about 15k instructions;
- the builtin's general path, which handles Proxies, Pairs, package path
  accessors, object hashes, binds, slices and `is default`. That path called
  `get_attr_type_constraint` and `find_public_class_attribute` on every store,
  and checked the element type twice.

Together a store cost about 39k instructions, against 6k for `%h<k> = v` on a
plain variable.

The common shape now takes a lane that stores in place. The shape is: an
instance's plain generated accessor of a Str-keyed `%` attribute, a Str key, a
plain item value, no method arguments and no bind. The lane runs at the call
site, before the general dispatch, and again at the head of the builtin for
any other caller. It keeps the general path's guarantees:

- It holds the invocant's structure lock.
- It refuses bound, Proxy and read-only elements.
- It makes both element type checks. The attribute's declared element type is
  memoized per class and accessor, keyed on the registry generation.

Any other shape, and any value that fails a check, goes to the general path.
The general path also reports the error.

Found in Anton's Trie-creation benchmark (#21074), whose trie `merge` stores
each merged child this way.
