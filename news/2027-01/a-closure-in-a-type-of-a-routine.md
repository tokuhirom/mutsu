# A closure in a type or a default inside a module's routine uses the routine's variable

```raku
unit module M;
my $n = "file";
sub f is export { my $n = "routine"; class K { has $.q = { $n }() }; K.new.q }
```

`f` gave `"file"` since the closures of a module's routines look their variables up in the module's file ([#26043](https://github.com/tokuhirom/mutsu/pull/26043)), and a closure in a parameter default did so before. The attribute defaults, the methods and the parameter defaults that stand in a routine are now told which variables the routines around them declare, as a closure and a nested sub already were.
