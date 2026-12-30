use Test;

plan 5;

# `(@a[0] := $v)` answers the container it bound; a bind to a value and one of
# a multi-dimensional element answer a value.

{
    my $x = 1;
    my @m[2;2];
    my \e = (@m[0;1] := $x);
    sub c { e = 9 }
    dies-ok { c }, 'an element of a shaped array';
    is $x, 1, '... leaves the variable alone';
}
{
    my @a = 1, 2;
    my \g = (@a[3] := Any);
    sub c { g = 9 }
    dies-ok { c }, 'an element bound to a type object';
}
{
    my $x = 1;
    my @a;
    my \e = (@a[0] := $x);
    e = 9;
    is $x, 9, 'an element bound to a variable';
}
{
    my $x = 1;
    my %h;
    my \e = (%h{"a";"b"} := $x);
    e = 9;
    is $x, 9, 'the same of a hash with two dimensions';
}
