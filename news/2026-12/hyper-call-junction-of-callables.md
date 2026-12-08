# `@list».(args)` autothreads a Junction of callables

A hyper call `@tests».(.IO)` sent `CALL-ME` to the Blocks inside a Junction
element instead of calling the Junction, and died with "No such method
'CALL-ME' for invocant of type 'Block'". A Junction element is now called as
`$j(args)` is, autothreading the call over its eigenstates (#20447).
Concurrent::File::Find keeps its file-type filter as `@types.any` in such a
list, so every `find` returned nothing.
