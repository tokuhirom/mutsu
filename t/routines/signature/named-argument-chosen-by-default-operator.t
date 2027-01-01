use Test;

plan 64;

# `k => %h<a> // 3` hands on the element that the operator chooses.

sub store(*%h) { %h<k> = 9; %h<k> }
sub incr(*%h)  { %h<k>++; %h<k> }
sub temped(*%h) { temp %h<k> = 9; %h<k> }

for 1..2 -> $round {
    my %g = a => 5; my @a = 5;
    is store(k => %g<a> // 3), 9, "`//` over an element ($round)";
    is %g<a>, 9, 'which is written';
    is store(k => @a[0] // 3), 9, 'an element of an array';
    is @a[0], 9, 'which is written';
    is incr(k => %g<a> || 3), 10, '`||`';
    is %g<a>, 10, 'writes the element';
    is incr(k => (%g<z> // %g<a>)), 11, 'the right operand, in parentheses';
    is %g<a>, 11, 'is written';
    is temped(k => %g<a> // 3), 9, '`temp` of the entry';
    is %g<a>, 11, 'is undone';
    is incr(k => True ?? %g<a> !! 3), 12, '`?? !!`';
    is %g<a>, 12, 'writes the element';
    nok %g<z>:exists, 'the test makes no element';
    dies-ok { store(k => %g<z> // 3) }, 'a value chosen refuses the write';
}

{
    my %g = a => { b => 5 }; my $calls = 0;
    sub key { $calls++; 'a' }
    is store(k => %g{key()}<b> // 3), 9, 'a nested element';
    is %g<a><b>, 9, 'is written';
    is $calls, 1, 'and its subscript runs once';
}

{
    my class C {
        method explicit(*%h) { %h<k>++; %h<k> }
        method implicit      { %_<k>++; %_<k> }
    }
    my %g = a => 5; my $x = 5;
    C.explicit(k => %g<a> // 3);
    C.implicit(k => %g<a> // 3);
    is %g<a>, 7, 'an argument of a method';
    C.explicit(k => $x // 3);
    C.implicit(k => item($x));
    is $x, 7, 'a variable, also behind `item`';
    store(k => item($x));
    is $x, 9, 'and for a sub';
}

{
    my %g = a => 5; my $x = 5;
    store(k => do { %g<a> // 3 });
    is %g<a>, 9, 'the operand a block answers';
    sub raw(\p) { p = 8 }
    raw(do { $x // 3 });
    is $x, 8, 'as a positional argument';
    my $y := do { %g<z> || %g<a> };
    $y = 4;
    is %g<a>, 4, 'and as the source of a bind';
}

{
    throws-like { temped(k => 1) }, X::Localizer::NoContainer, '`temp` of an entry that is a value';
    sub let-it(*%h) { let %h<k> = 9 }
    throws-like { let-it(k => 1) }, X::Localizer::NoContainer, '`let` too';
    my $x = 3;
    my $n = Map.new((k => $x));
    { temp $n<k> = 4; is $x, 4, 'an entry of a Map that is a container' }
    is $x, 3, 'is put back';
    my %m := Map.new('k', 5);
    throws-like { let %m<k> = 7; False }, X::Localizer::NoContainer, 'but not let of a value in one';
    throws-like { temp %m<k> = 7 }, X::Localizer::NoContainer, 'nor temp';
    is %m<k>, 5, 'which keeps it';
    my %h; %h<k> := 5;
    throws-like { temp %h<k> = 2 }, X::Localizer::NoContainer, 'an entry bound to a value';
}
{
    # The operand is asked once.
    my $asked = 0;
    my class Asked { method AT-KEY($) { $asked++; 4 } }
    my %o := Asked.new does Associative;
    sub take-it(:$k) { $k }
    is take-it(k => %o<a> // 3), 4, 'an object behind a `%` variable';
    is $asked, 1, 'answers once';
    my class D { has $.k; method twice(:$k is copy) { $k *= 2 } }
    my $x = 5;
    my $d = D.new(k => $x // 3);
    $x = 6;
    is $d.k, 5, 'a constructor takes the value';
    is D.twice(k => $x // 3), 12, 'a parameter that is a copy';
    is $x, 6, 'leaves the variable';
}
{
    # The body names `%h` in the `temp` alone.
    sub only-let(*%h) { let %h<k> = 9; Nil }
    my $x = 5;
    only-let(k => $x);
    is $x, 5, '`let` puts the variable back';
}

# The test of an element that is not there asks for its default.
{
    my sub f(:$k) { $k }
    my sub w(:$k is raw) { $k = 9 }
    my %h is default(7);
    my @a is default(4);
    is f(k => %h<a> // 3), 7, 'the default of a hash is defined';
    is f(k => @a[2] // 3), 4, 'that of an array';
    is f(k => %h<a> || 3), 7, 'and true';
    is f(k => %h<a> && 3), 3, 'also for &&';
    is-deeply (%h<a> // 3, 2), (7, 2), 'in a list';
    is %h.elems + @a.elems, 0, 'the test makes no element';
    w(k => %h<a> // 3);
    is %h<a>, 9, 'a write makes it';
    my class D { method defined { False }; method Bool { False } }
    my %d = a => D.new;
    is f(k => %d<a> // 3), 3, "an object's own .defined is asked";
    is f(k => %d<a> || 3), 3, 'and its own .Bool';
}

# A Failure in the element is handled by the test, as one that is a value.
for ('//', { f-of(k => $_[0] // 3) }), ('||', { f-of(k => $_[0] || 3) }) -> ($op, &call) {
    my @a = Failure.new('x'), 2;
    is call(@a), 3, "`$op` of an element with a Failure";
    ok @a[0].handled, 'handles it';
}
sub f-of(:$k) { $k }
