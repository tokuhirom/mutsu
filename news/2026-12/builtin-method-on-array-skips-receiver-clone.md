# A built-in method call on an Array or Hash no longer clones its receiver to check for roles

Before it answers from the method table, the built-in method-site lane asks
whether `does` has composed roles onto the receiver's Array or Hash node
(`aggregate_current_view`, ADR-20967). That probe cloned the receiver value
before it looked at the node, and dropped the clone again on a plain node,
which is nearly every node. Now a plain node answers before anything is
cloned.

`@a.elems` (#8888) costs about 160 fewer instructions per call: the probe
goes from about 218 to 58 instructions, and the whole loop iteration from
about 3.0K to 2.85K (release, callgrind slope over 2,000 vs 12,000
iterations). Every other dispatch path that takes the composed view of an
Array or Hash gains the same.
