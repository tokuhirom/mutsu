# A role on a shared array is seen across threads

ADR-20967 slice 4 pins the threading side of storing a `does` composition on
the shared Array/Hash node: a role composed before `start` is seen by every
worker through any holder of the node, concurrent readers of a composed
array keep dispatching role methods and smartmatching, and a `does` made on
a worker is seen by the main thread after the join. The composition is
written through the node's exclusive (striped) path like any structural
store, so nothing a program cannot see becomes unsafe.
