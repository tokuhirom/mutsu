# Subscript fetch and delete protocol calls run through the compiled resolver

`$obj<k>:delete` and `$obj[i]:delete` on an object with its own `DELETE-KEY` or `DELETE-POS`
used to call it by name through the runtime dispatcher, once per key for a slice, and so did
the user `elems` a WhateverCode index (`$obj[*-1]:delete`) is resolved against. The same held
for the `AT-KEY`/`AT-POS` step an lvalue subscript chain takes through an object
(`$obj<a><b> = v`, `$obj[0][1] = v`). These sites now dispatch through the compiled method
resolver, so multi candidates and inherited methods run as compiled bytecode through the
method caches. An `is rw` accessor still hands its container to the chain, because its
compiled rw tail is the same either way. The slow-path ratchet drops from 82 to 76 call
sites. Part of #20195.
