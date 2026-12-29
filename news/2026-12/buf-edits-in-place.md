# `Buf` operations work on the buffer in place

Storing past the end of a `Buf`, `pop`, `shift`, `splice`, `reallocate` and
`subbuf-rw` used to unpack and repack every element, so each one cost time in
proportion to the buffer. They now edit the bytes in place, and `$b[$i]`,
`$b[$i] = $n`, `$b.push($n)` and `$b.pop` on a variable take a short route.
`$object.buffer.pop` and `@buffers[1].shift` also remove the element now; they
used to answer it and leave the buffer as it was.
