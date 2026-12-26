# `token x:sym«a»` and `token x:sym<a>` declare the same name

All three ways to quote the value of a `:sym` pair (`<a>`, `«a»` and `<<a>>`)
give the rule one name, `x:sym<a>`, in the declaration and in a call
(`<x:sym«a»>`). Only a value that holds an angle bracket is written `«>»`. A
pattern can also call a method with such a name (`method x:sym<a>`).

`my token x { ... }` and `our token x { ... }` in a class body are no methods
of the class, also when the declaration is a term (`my $r = my token x { a }`),
and each run of such a term gives a new regex (#24695).
