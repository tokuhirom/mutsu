# `import` brings in what a nested package exports

`module M { class C { constant K is export = 3; class J is export { } } }; import M`
binds `K` and `J`: a constant, a type and an `our` variable marked `is export`
are exported out of every package around the declaration, as in rakudo.
