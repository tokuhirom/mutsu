# Nested subs of one name in a sub and in a method

```raku
sub f($d) { my sub p(*@r where { True }) { $d }; p() }
class C { method m($d) { my sub p(*@r where { True }) { $d }; p() } }
f(2);
say C.m(7);   # 7, was 2
```

The second `p` read the variables of the first. This happened on calls that take
the general path, such as those of a sub that has a slurpy with a `where` clause,
once a sub of the file had run a nested sub of the same name.

The cached compile of a module with a `react` block no longer depends on what the
process compiled before it, which `MUTSU_PRECOMP_VERIFY=1` reported.
