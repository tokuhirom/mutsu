# LeftistHeap's methods run specialized in Anton's Grid benchmark

In Anton's Grid-graph benchmark, LeftistHeap's `insert` and `!merge-nodes`
now run in specialized method bodies (ADR-22739). Before, they gave up and
kept running on method frames. Five things had stopped them:

- One `is rw` method parameter anywhere in the program (Graph has some)
  made every specialized call site give up. Now only a callee that really
  binds the argument's container does.
- Passing a `$!attr` argument made the specialized body give up.
- An exported class named in a module's methods (`HeapNode.new`) missed the
  bare-word memo, because the export binds the class's term name too.
- A `Mu $value` parameter holding an itemized array (`$h.push([$v, $prio])`)
  made the specialized body give up.
- A store of an object into a class-typed attribute (`has HeapNode $.root`)
  was left to the frame. It is now checked by the type and stored at once.

A method frame also accepts the type object of a user-class parameter
(`HeapNode $first` called with an undefined node) instead of passing it to
the general binder.

Grid 60x60 drops from 6.51G to 5.75G instructions (-11.7%). Grid 200x200
takes 9.8 s, down from 12.5 s (rakudo: 8.8 s).
