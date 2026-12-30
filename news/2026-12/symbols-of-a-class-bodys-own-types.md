# A type declared in a class body names its own symbols there

In the code of a class (or role) that declares a type `G` of its own,
`$G::x`, `@G::a`, `G::f()`, `&G::f`, `G::z` and `G::.keys` now mean that `G`.
Before, they named a `G` of the surrounding scope, or nothing at all, and a
store such as `$G::n++` was lost:

```raku
my class C {
    my class G { our $n = 0; our sub f { 4 } }
    method k { $G::n++; ($G::n, G::f()) }
}
say C.k;   # (1 4)
```
