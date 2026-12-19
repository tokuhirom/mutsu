# A bare `Class.new` loop is cheaper again

Following the first #22816 change, a bare `Class.new` now:

- reads the class name's memo (`P` in `P.new`) with one atomic load when it
  is a type object that holds under any package, instead of a lock and a
  value clone;
- replays the construction site's memo while borrowing it (no reference
  count traffic), and without lending out the stack when there are no
  arguments;
- clones the class's slot template straight into the new object's node
  when there is nothing to store or seed.

A `$t = P.new` loop went from about 3,070 to 2,760 instructions per object.
