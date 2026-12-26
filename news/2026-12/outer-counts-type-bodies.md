# `OUTER::` counts the body of a class and a role

The body of a class or a role is a scope between a method and the file.
`OUTER::` now names its variables from methods, attribute defaults, `our` subs
and statements of the body, for reads and for writes (ADR-23781, #24254):

```raku
my $x = 1;
class A {
    my $x = 3;
    method m { my $x = 2; $OUTER::x ~ $OUTER::OUTER::x }
}
say A.m;                                       # 31, was Nil
```

A class in a block whose `my $x` hides variables of the block and of the file
reads its own again; its methods read the file's.
