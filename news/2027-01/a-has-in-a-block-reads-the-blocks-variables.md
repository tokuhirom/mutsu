# A `has` in a block of a class body reads the block's variables

```raku
class B { { my $v = 3; has $.a = $v; method m { 5 } } }
say B.new.a;   # 3
```

This stopped with "Variable '$v' is not declared" since the class declares the attribute whether the block runs or not ([#26037](https://github.com/tokuhirom/mutsu/pull/26037)); before that the attribute was missing. The block now hands the attribute its default when it runs, with the variables and the routines around it, and the default reads those variables as they are when an object is made.
