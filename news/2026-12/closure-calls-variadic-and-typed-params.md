# Closures with a slurpy or class-typed parameter are cheaper to call

Calling a closure held in a variable costs less when its signature ends in a
slurpy (`-> *@x { @x.elems }`, `sub (*@x, *%o) { ... }`), has a parameter typed
with a class, role or subset of the program (`-> Point $p { $p.x }`), or takes
more than one list apart (`-> ($a, $b), ($c, $d) { ... }`).
