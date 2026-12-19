# Faster `.keys` and `.push` on a collection an expression produced

Two kinds of method call on a `Hash` or `Array` that an expression produced
(`$node.children.keys`, `$node.children.push: $k => $v`) skipped the fast
paths and ran the whole generic method-call probe chain (#22596):

- `for $t.children.keys { ... }` asks the call for its container, so that
  `for $o.attr { $_ = ... }` can alias an `is rw` attribute. The method-table
  site lane declined every call under that request. A plain `Hash`, `Array`
  or `List` has no container to give for a method other than the element
  producers (`.values`, `.kv`, `.pairs`, `.reverse`, `.sort`, `.Seq`), so the
  lane now answers those calls. The `for ... .keys` loop body went from about
  28.9k to 21.1k instructions per iteration.
- `.push`, `.append`, `.unshift` and `.prepend` with scalar, `Pair` or object
  arguments now reach the method table's mutating row directly
  (`vm_collection_append_lane`). Every step of the generic chain declines for
  such a call; the lane checks the program state those steps check (a user
  `^find_method`, a `.wrap` chain, a user override of the row, a pending Proxy
  subclass attribute).
