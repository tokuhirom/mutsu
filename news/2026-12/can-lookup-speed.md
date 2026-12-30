# `.can` is faster and no longer sees private methods

`$obj.can('name')` answers from the same per-class memory as `$obj.^can('name')`
and no longer rebuilds the method objects on every call, on plain strings and
numbers as well. `.can` and `.^can` also stopped reporting a private method
(`method !name`).
