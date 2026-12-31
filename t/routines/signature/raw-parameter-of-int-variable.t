use Test;

# A native variable has no Scalar: a raw parameter binds the value it has, and
# a store to the parameter is refused (#25797).

plan 27;

sub raw($x is raw)  { $x = 5 }
sub term(\x)        { x = 5 }
sub step($x is raw) { $x++ }
sub alias($x is raw) { my $y := $x; $y = 5 }
sub wr($x is rw)    { $x = 5 }

{
    my int8 $s = 2;
    dies-ok { raw($s) }, 'int8: is raw';
    dies-ok { term($s) }, 'int8: a sigilless parameter';
    dies-ok { step($s) }, 'int8: ++';
    dies-ok { alias($s) }, 'int8: an alias of the parameter';
    is $s, 2, 'and the variable keeps its value';
    wr($s);
    is $s, 5, 'an is rw parameter writes it';
}
{
    my str $s = "a";
    dies-ok { raw($s) }, 'str: is raw';
    dies-ok { term($s) }, 'str: a sigilless parameter';
    is $s, "a", 'and the variable keeps its value';
}
{
    my num32 $s = 1e0;
    dies-ok { raw($s) }, 'num32: is raw';
    is $s, 1e0, 'and the variable keeps its value';
}
{
    my int $s = 1;
    dies-ok { raw($s) }, 'int: is raw';
    my &closure = { $s };
    dies-ok { raw($s) }, 'int: a variable that a closure captures';
    is closure(), 1, 'and it keeps its value';
}
{
    my sub nested { my str $s = "a"; my $died = !(try { raw($s); 1 }); ($died, $s) }
    is-deeply nested(), (True, "a"), 'in a sub';
    my sub deep { my sub f { my str $s = "a"; raw($s); $s }; f() }
    dies-ok { deep() }, 'in a nested sub';
    my sub copy(int $s is copy) { my $died = !(try { raw($s); 1 }); ($died, $s) }
    is-deeply copy(1), (True, 1), 'a parameter that is a copy';
}
{
    my class C {
        has int $!n = 3;
        has str $!q = "a";
        has Int $!i = 3;
        method n { raw($!n) }
        method q { raw($!q) }
        method i { raw($!i); $!i }
        method w { wr($!n); $!n }
        method values { ($!n, $!q) }
    }
    my $o = C.new;
    dies-ok { $o.n }, 'a native attribute';
    dies-ok { $o.q }, 'a str attribute';
    is-deeply $o.values, (3, "a"), 'both keep their values';
    is $o.i, 5, 'an Int attribute is written';
    is $o.w, 5, 'an is rw parameter writes a native one';
}
{
    my int $s = 1;
    my sub through($y is rw) { raw($y) }
    through($s);
    is $s, 5, 'an is rw parameter hands on the variable';
    my sub capture(|c) { c[0] = 6 }
    capture($s);
    is $s, 6, 'and so does a capture';
}
{
    my int $s = 1;
    my sub value($x is raw) { $s = 7; $x }
    is value($s), 1, 'the parameter holds the value it was given';
    my Int $i = 1;
    raw($i);
    is $i, 5, 'a variable of a class type is written';
    my int @a = 1, 2;
    raw(@a[0]);
    is @a[0], 5, 'and an element of a native array';
}
