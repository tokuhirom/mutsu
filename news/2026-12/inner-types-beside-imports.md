# A type or constant of an inner scope beside an imported one

After `use M`, where `M` exports an `enum Dir`, a `role Shape` and a
`constant LIMIT`, a declaration of the same name in a block, a module or a class
is what the name means there, as in Rakudo:

```raku
{ class Dir { method z { 5 } }; say Dir.z; say EVAL 'Dir.z' }
{ my class Shape { }; sub f(Shape $s) { }; f(Shape.new); say Shape.new ~~ Shape }
module A { constant LIMIT = 3; our sub l { LIMIT } }; say A::l;
```

These found the imported type, or died. The same goes for a sigilless variable
or a constant of the program: `my \x = 42; module A { constant x = 3; our sub l
{ x } }; say A::l` prints 3, and so does the `our \x` of a class in its methods.
