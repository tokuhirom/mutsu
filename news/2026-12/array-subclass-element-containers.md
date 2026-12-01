# `is Array` subclasses hand out element containers

An `is Array` subclass instance now answers `.values`, `.kv`, `.pairs`,
`.reverse`, `.sort` and `.Seq` with its backing array's own element
containers, as a plain `Array` does. Before, the subclass delegation answered
those methods with snapshot values, so `$_++ for $obj.values` was lost and, once
`for` started rejecting bare topics passed to `is rw` parameters (#19722),
PDF's `PDF::COS::Tie!tie-container` died with "Parameter '$lval' expects a
writable container". This restores PDF 0.6.17's `t/cos-tie-entry.t` and
`t/indobj-stream.t` (#19736).

Regression coverage: `t/collections/array/array-subclass-element-containers.t`.
