Closure signatures retain an object constraint named through a
constant. Reflection reports the object's class as the nominal type and
the original object as a constraint, even after the declaring scope has
exited. (#21086)
