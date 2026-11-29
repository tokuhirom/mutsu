# Releasing a container no longer checks an empty work list

Dropping the last reference to a container goes through `release_nested`, which
bounds the native recursion of nested releases (#11217): past 256 nested levels
it parks words on a thread-local work list that the outermost release drains.
Every outermost release called the drain, which borrowed that list -- a
thread-local with a destructor, so each access also paid its registration
check -- only to find it empty, as it always is below 256 levels.

A second thread-local, a plain counter of parked words with a const initializer
and no destructor, now gates the drain. On `bench-class` that is about 12
instructions fewer for each of its 254,000 container releases: `method-call`
went from 228.45M to 227.48M instructions and `bench-class` from 413.30M to
410.27M. `t/collections/array/array-deep-nesting-drop.t` pins 100,000-deep
drops, a second deep drop after the first, a shared inner structure, deep drops
on four threads and ordinary shallow drops.
