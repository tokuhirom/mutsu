# A type declared in a role's method belongs to the role

`my class A` in a method of `role R` is `R::A`, as in rakudo, and no longer
gives way to an `A` that the role's body declares (#24528):

```raku
role R {
    my class A { method v { 1 } }
    method m { my class A { method v { 2 } }; A.v }
}
class C does R { }
say C.m;    # 2, was 1
```

`.package` of a `multi` that declares no `proto` is `Mu`.
