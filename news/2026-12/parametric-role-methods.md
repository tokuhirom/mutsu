# Methods of a parametric role are as fast as a class's own

A method composed from a role with type parameters (`role R[::T]`) took a slow path on every call, whether or not its body looks at `T`. One that does not now runs like any other method of the class: `method five { 5 }` went from about 1,500 ns to a few.
