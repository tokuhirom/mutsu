# Names in an `EVAL` of a called sub, and names used ahead of their package

The code of a sub means the packages and classes declared where it is written,
in an `EVAL` and in `P::<$q>` too:

```raku
my package P { our $q = 4 };
sub f { EVAL '$P::q' };
{ my package P { our $q = 5 }; say f }    # 4, was 5
```

Also ([#25218](https://github.com/tokuhirom/mutsu/issues/25218)):

- `A::f()` works ahead of `class A { our sub f { } }`, as it did for a module.
- A call of a `my &f` outside its block is refused while compiling.
- `&M::f.wrap(...)` keeps its effect when it stands ahead of `module M`, and
  `&M::f` read as a value is the wrapped routine.
- `::('Dir')`, `L[Int]` and code in a regex find an inner type or constant that
  hides an outer sigilless variable.
