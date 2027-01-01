# A method binds the variable around its class

`$b := x` in a method now binds the variable of the file or block around the
class, as in a sub. Before, the method wrote `x` into the variable that `$b` was
bound to:

```raku
my $n = 0;
my $b := $n;
class C { method g(\x) { $b := x } }
my $q = 7;
C.g($q);
$b++;
say "$b $q $n";   # 8 8 0 (was: 1 7 1)
```

A closure made before the class or sub sees the new binding too, and so does
the code around an attribute's default that binds (`has $.a = ($b := 5)`).

A method of a class nested in another class inside a block writes the block's
variables. Its `$b = 5` was lost before.
