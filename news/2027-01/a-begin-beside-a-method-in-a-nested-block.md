# A computed constant beside a method in a nested block no longer stops a program

A class with a `BEGIN` or a computed constant that reads a variable, and a
`method` in a nested block of its body, failed to compile, in a module as in a
program (#26028):

```raku
my $z = 200;
class B {
    constant k = $z.defined;
    { method y { 1 } }
}
```

Such a class is converted to RakuAST and back as a whole, and what the `BEGIN`
left behind (containers of the running process) has no node. It now waits
outside the tree and is put back.

A module's `constant k = $z.defined` in a class or package also changed its
value once the module came from the cache: the cached tree computes it again,
and did so after the module had assigned `$z`. It is computed ahead of the
module's statements, and so is a `BEGIN` in a block of a class body.

A `has` in a block of a class body declares its attribute now
(`class A { { has $.a = 3 } }`), and a method in such a block reads what a
`BEGIN` stored into an array or hash of the block.
