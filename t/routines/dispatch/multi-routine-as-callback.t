use Test;

# A `multi` called through its value (`@a.map(&p)`, `f(&p)`): from the second
# call on, the winner recorded for the argument types runs directly.
plan 27;

multi a(Int $x) { "i$x" }
multi a(Str $x) { "s$x" }
proto b($) {*}
multi b(Int $x) { "i$x" }
multi b(Str $x) { "s$x" }
sub call(&f, |c) { f(|c) }

my @mixed = 1, 'x', 2, 'y';
for 1, 2 {
    is @mixed.map(&a).join(' '), 'i1 sx i2 sy', "map, types in turn, pass $_";
    is @mixed.map(&b).join(' '), 'i1 sx i2 sy', "map through a proto, pass $_";
    is @mixed.map({ call(&a, $_) }).join(' '), 'i1 sx i2 sy', "through a parameter, pass $_";
}

# The value decides.
multi w(Int $x where * > 2) { 'big' }
multi w(Int $x) { 'small' }
multi lit(0) { 'zero' }
multi lit(Int $x) { 'n' }
for 1, 2 {
    is (1, 3, 2, 4).map(&w).join(' '), 'small big small big', "a where clause, pass $_";
    is (0, 1, 0).map(&lit).join(' '), 'zero n zero', "a literal parameter, pass $_";
}

# Parameters that bind the element.
multi up(Int $x is rw) { $x++; $x }
multi up(Str $x is rw) { $x ~= '!'; $x }
my @n = 1, 'q', 3;
for 1, 2 {
    @n.map(&up).eager;
    is @n.join(' '), (2 + $_ - 1) ~ ' q' ~ '!' x $_ ~ ' ' ~ (3 + $_), "is rw writes the element, pass $_";
}

# A copy and a plain parameter leave the element alone.
multi cp(Int $x is copy) { $x = $x * 10; $x }
multi cp(Str $x is copy) { $x ~= '?'; $x }
my @c = 1, 'q';
for 1, 2 {
    is @c.map(&cp).join(' '), '10 q?', "is copy, pass $_";
    is @c.join(' '), '1 q', "and the array as it was, pass $_";
}

# Itemized and aggregate elements.
multi shape(Positional $x) { 'P' ~ $x.elems }
multi shape(Associative $x) { 'H' }
multi shape($x) { 'x' }
multi flat-count(+@x) { @x.elems }
my @e = [1, 2], { a => 1 }, 7;
for 1, 2 {
    is @e.map(&shape).join(' '), 'P2 H x', "aggregates, pass $_";
    is @e.map(&flat-count).join(' '), '1 1 1', "an itemized element stays one item, pass $_";
}

# Redispatch.
multi nx(Int $x) { 'int ' ~ callsame }
multi nx(Any $x) { "any $x" }
multi sw(Int $x) { $x > 2 ?? 'big' !! samewith($x + 1) }
multi sw(Str $x) { samewith($x.Int) }
multi cw(Int $x) { callwith($x + 1) }
multi cw(Any $x) { "any $x" }
for 1, 2 {
    is (1, 2).map(&nx).join(','), 'int any 1,int any 2', "callsame, pass $_";
    is (1, '2').map(&sw).join(','), 'big,big', "samewith, pass $_";
    is (1, 2).map(&cw).join(','), 'any 2,any 3', "callwith, pass $_";
}

# Two arguments.
multi two(Int $a, Int $b) { $a * 10 + $b }
multi two(Str $a, Str $b) { "$a+$b" }
for 1, 2 {
    is (1, 2, 3).reduce(&two), 123, "reduce, pass $_";
    is (1, 2, 3, 4).map(&two).join(' '), '12 34', "map in pairs, pass $_";
}
is <a b c>.reduce(&two), 'a+b+c', 'and with other types';

# The family changes between calls.
{
    multi a(Rat $x) { "r$x" }
    is (1, 1.5, 'x').map(&a).join(' '), 'i1 r1.5 sx', 'a candidate of an inner scope';
}
throws-like { (1.5,).map(&a).eager }, X::Multi::NoMatch, 'gone after it';
my $handle = &a.wrap(-> |c { '<' ~ callsame() ~ '>' });
is (1, 'x').map(&a).join(' '), '<i1> <sx>', 'wrapped';
&a.unwrap($handle);
is (1, 'x').map(&a).join(' '), 'i1 sx', 'and unwrapped';
is call(&a, any(1, 2)).gist, 'any(i1, i2)', 'a junction is threaded';

multi inner-state(Int $x) { state $n = 0; ++$n }
multi inner-state(Str $x) { state $n = 50; ++$n }
is (1, 'x', 1, 'x').map(&inner-state).join(' '), '1 51 2 52', 'state variables';

multi dyn(Int $x) { $*D }
multi dyn(Str $x) { $*D ~ $x }
{
    my $*D = 'd';
    is (1, 'x').map(&dyn).join(' '), 'd dx', 'a dynamic variable of the caller';
}
multi early(Int $x) { return 'two' if $x == 2; 'other' }
multi early(Str $x) { for $x.comb { return $_ } }
is (1, 2, 'xy').map(&early).join(' '), 'other two x', 'return';

sub outer($t) {
    multi inn(Int $x) { $t + $x }
    multi inn(Str $x) { $t ~ $x }
    (1, 'x', 2).map(&inn).join(' ')
}
is outer(1), '2 1x 3', 'a family of a routine';
is outer(5), '6 5x 7', 'sees the variable of each run';
is await((^4).map({ start { (1, 'x').map(&a).join } })).join(','), 'i1sx,i1sx,i1sx,i1sx', 'in threads';
