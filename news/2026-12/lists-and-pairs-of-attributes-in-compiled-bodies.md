# Methods that return a list or a Pair of attributes stay compiled

`method size { ($!w, $!h) }` and `method entry { name => $!name }` hand out the
attributes' own containers: a store into the list reaches the object. The
type-specializing tier did not know how to make such a container, so every call
stopped at that point and ran the rest in a full frame. The compiled body now
takes the attribute's container itself, with the type, the default and the name
the attribute declares.

A body that also stores into an attribute (`$!w = 1; ($!w, 2)`) still leaves the
list to the frame.
