# A closure keeps to the private attributes of the class it is written in

When a class and its parent both declare `$!v`, a closure made by the parent's method and called after that method returned worked on the child's `$!v` in `cas $!v, …`, `$!v⚛++` and `$!v++`, and a plain assignment was checked against the type the child gave its attribute. All of these now use the attribute, and the type, of the class the closure is written in, as Rakudo does.
