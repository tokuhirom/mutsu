# Multi-dimensional stores no longer race beside an element of another shape

`$obj.h{3;4;5} = v` walked every element of the hash to decide whether it may lock it, since a
number is no string key. An element that is no hash, such as the value of `$obj.h{1;2}`, made it
store without the lock, and a second thread then crashed or waited forever. Only the elements that
the subscripts name are looked at now.

An element store through an `is rw` method of the program (`method h is rw { ...; %!h }`) no longer
holds the container's lock while the method runs: it stopped for ever when the method awaited
another thread that used the same container (#25590).
