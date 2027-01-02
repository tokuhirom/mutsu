# Calls of a method taken with `.^lookup` are faster

`my &m = C.^lookup('name'); m($obj, 1)`, `$obj.$m(1)` and
`&m.assuming($obj)(1)` looked up, on every call, which method of which class
the object stands for. That is now remembered for the objects called last,
until a class changes.
