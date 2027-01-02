# An element store through an accessor keeps other threads out

`$obj.h<k> = v` in one thread and `$obj.h<k>:delete` in another could corrupt the heap: the store
locked the object's attributes only, and the delete the container. The store now locks both, also
when the method that hands out the container has another name than its attribute. CI on `main` had
died of it in `t/vm/spec-body-reads-shared-containers.t` (#25590).

Reading an array attribute and `$obj.a[$i]++` also looked at the elements without the lock, which
ended in an internal error beside a `.shift`.
