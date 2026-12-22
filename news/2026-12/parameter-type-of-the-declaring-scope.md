# A parameter's type is the class its signature names, not a caller's namesake

`class C { }; sub f(C $x) { }` accepted an instance of a caller's own
`my class C`, because the type was looked up by name at the call. The compiler
now records which declaration the name means where the signature is written, and
the argument is checked against that class: for subs, multis, methods, blocks,
return types and attributes (#23111).
