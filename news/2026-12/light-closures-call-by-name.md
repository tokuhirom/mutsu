# A block that calls your subs no longer pays for a full call frame

A pointy block such as `-> $x { basis($x, $i) }` used the general closure
call as soon as it called a routine by name: the block's own frame cost more
than the routine. Such a block now runs on the light closure call. It
resolves names through the scope it was written in, as before (#23854).

`&f(...)` with a block in `&f` takes that path directly, also with a slip
(`&f(|@args)`), and the question whether an argument is passed as its
container is put to the block itself, not looked up by name (#23853).
