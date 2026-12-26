use Test;

# A call that passes only bare values fills `*@x` with bare elements, so its
# result cannot be assigned through (#24449).

plan 17;

my $v = 5;

my &block = -> *@x { @x[0] };
throws-like { block(3, 4) = 5 }, X::Assignment::RO, 'a pointy block', message => /'immutable Int (3)'/;
throws-like { block(3, 4) = $v }, X::Assignment::RO, 'with the value of a variable';

sub f(*@x) is rw { @x[0] }
throws-like { f(3, 4) = 5 }, X::Assignment::RO, 'a named sub', message => /'immutable Int (3)'/;
throws-like { f(3, 4) = $v }, X::Assignment::RO, 'with the value of a variable';
throws-like { f(|(1, 2)) = 5 }, X::Assignment::RO, 'a slipped list of values';
lives-ok { f(3, my $n = 4) = 5 }, 'one argument in a container makes them all containers';

multi mu(Int $a, *@x) is rw { @x[0] }
throws-like { mu(1, 2) = 5 }, X::Assignment::RO, 'a multi';

sub t(*@x) is rw { return-rw @x[1] }
throws-like { t(3, 4) = 1 }, X::Assignment::RO, 'return-rw';

my class C {
    method m(*@x) is rw { @x[0] }
    method h(*%h) is rw { %h<a> }
}
throws-like { C.m(3) = 5 }, X::Assignment::RO, 'a method';
throws-like { C.m(3) = $v }, X::Assignment::RO, 'with the value of a variable';
throws-like { C.h(:a(3)) = 5 }, X::Assignment::RO, 'an entry of *%h';

sub copy(*@x is copy) is rw { @x[0] }
lives-ok { copy(3) = 5 }, 'a copy has containers';

{
    my \r = f(3, 4);
    throws-like { r = 5 }, X::Assignment::RO, 'a sigilless name bound to the result';
    is r, 3, 'which keeps the value';
}

{
    my %b;
    %b<a> := 5;
    sub entry is rw { %b<a> }
    throws-like { entry() = 3 }, X::Assignment::RO, 'an entry bound to a value';
}

{
    sub s1($x is rw) is rw { $x }
    my @l = 1, 2;
    s1(@l[1]) = 7;
    is-deeply @l, [1, 7], 'an `is rw` parameter still hands out its container';
    f(@l[0]) = 9;
    is-deeply @l, [1, 7], 'and `*@x` holds copies';
}
