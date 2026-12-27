use Test;

# What a statement leaves behind for the ones after it: the read-only mark
# of a binding, the value of a constant, and the names of an ended block
# (#25131).

plan 13;

class Bound {
    my $x;
    $x := 5;
    method set       { $x = 3 }
    method increment { $x++ }
    method get       { $x }
}
my $x = 3;
dies-ok { Bound.set }, 'a class variable bound to a value is read-only';
dies-ok { Bound.increment }, 'for ++ too';
is Bound.get, 5, 'and keeps its value';
is $x, 3, 'the variable of the same name outside is another one';

class Again {
    my $y := 5;
    $y := my $ = 6;
    method set { $y = 7; $y }
}
is Again.set, 7, 'binding it to a container makes it writable';

{
    constant C = my $n = 6;
    $n = 7;
    is C, 6, 'a constant holds the value, not the variable';
}
{
    constant D = my @a = 1, 2;
    @a.push: 3;
    is D.elems, 3, 'a constant that is an array is that array';
}

{
    my $z := $_ given 5;
    dies-ok { $z = 3 }, 'a variable bound to a value by a statement with given';
    is $z, 5, 'keeps that value';
}
{
    my $a = 1;
    my $z := $_ given $a;
    $z = 3;
    is $a, 3, 'one bound to a variable writes to it';
}

{ my &foo = { 1 } }
enum Letters <foo bar>;
is foo.key, 'foo', 'an enum value named like a routine of an ended block';
is foo.value, 0, 'is that value';
{
    my &later = { 8 };
    my $c = { later };
    is $c(), 8, 'a routine of an enclosing block is called';
}
