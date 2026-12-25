use Test;

# The block of `given $v -> $x` may assign to `$v` itself. The value `$x` was
# bound to is not written back over it, also when that value is not equal to
# itself (`NaN`), and a `-0e0` written through `$x` is a write.

plan 7;

{
    my $v = NaN;
    my $seen;
    given $v -> $x { $v = 7; $seen = $x }
    is $v, 7, 'given: the assignment to the source stays';
    is $seen, NaN, 'given: the parameter keeps its value';
}
{
    my $v = NaN;
    with $v -> $x { $v = 7 }
    is $v, 7, 'with: the assignment to the source stays';
}
{
    my $v = NaN;
    if $v { } else -> $x { $x.so }
    given $v -> $x { $v = 7 }
    is $v, 7, 'the same after an else block that took the value';
}
{
    my %h = a => NaN;
    given %h<a> -> $x { %h<a> = 5 }
    is %h<a>, 5, 'given: an assignment to the source element stays';
}
{
    my $v = 0e0;
    given $v -> $x is rw { $x = -0e0 }
    is $v.Str, '-0', 'a negative zero written through the parameter arrives';
}
{
    sub same($v) { if $v { } else -> $x { $x.so }; given $v -> $x { $x.so }; $v }
    is (same(1), same(0), same(NaN)).join(' '), '1 0 NaN', 'a parameter read after both blocks';
}
