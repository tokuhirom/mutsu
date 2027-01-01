# Stores by threads into computed containers, and checked array attributes

- Element stores of several threads through an expression (`f(){$key} = $v`, `f()[$i] = $v`), or into an object hash inside another hash (`%outer<k>{$key} = $v` with `my %inner{Str}`), no longer lose values or crash the process.
- `$object.x = "a"` with `has Int @.x` is refused, as a list of strings already was.
