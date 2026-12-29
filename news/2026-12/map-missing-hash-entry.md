# Writing through map can create a hash entry

A block ending in `%h{$_}` now returns a writable element even when
the key is absent. A store through the loop topic or an `is rw` parameter
inserts the key. Reading the result leaves the hash unchanged (#25331).
