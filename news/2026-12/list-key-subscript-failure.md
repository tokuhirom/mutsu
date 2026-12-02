# A key subscript of a List or Array is a Failure

`$list<n>` and `@array<n>` died where they were read, and always said
"Type Array does not support associative indexing.", even for a List. Rakudo answers
them through `Any.AT-KEY`, which returns a Failure: reading `$l<n>` does not die,
`.exception.message` names the actual type (`List`, `Array[Int]`, a subclass of
`Array`), and the Failure throws only when sunk. mutsu now does the same.
