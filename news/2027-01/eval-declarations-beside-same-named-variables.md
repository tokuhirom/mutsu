# An `EVAL` keeps its own variables to itself

An `our`, a `state` or a regex's code inside an `EVAL` no longer reads or writes a variable of the same name around the sub or the `.map` block that holds the `EVAL`. A closure with an `EVAL` in it finds the variables of its own sub, also when the sub is called from a `.map` or `.grep` block that declares the same name. `$OUR::v := …` in a method or a nested package now stores in the package that the code is written in.
