# `P::I` in a type means the package of the scope that wrote it

A block that declares `my package P` no longer changes what `P::I` means in the
routines it calls. The type of a parameter, a variable, a return value, an
attribute or a container's elements, and the right side of `~~` and `when`, are
those of the `P` in scope where the code was written:

```raku
package P { class I { method z { 4 } } }
sub f(P::I $x) { $x.z }
my $o = P::I.new;
{
    my package P { our class I { } }
    say f($o);   # 4; was a type check failure
}
```
