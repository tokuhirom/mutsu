# A `gather` suspends in a routine called from a loop or a block

`gather { while 1 { f() } }`, where `f` takes in an endless loop, is lazy now.
The same holds for a call in `loop`, `repeat`, `given`, `when`, `default` or a
bare block (#23847). An `await` in a routine called from one of these inside a
`start` block no longer keeps a thread waiting.
