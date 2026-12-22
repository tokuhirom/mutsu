use Test;

# #22962, part 9: more constructs that rakudo 2026.11 parses and
# mutsu-syntax rejected. Expectations are rakudo's.

plan 16;

is-deeply (1;;2), (1, Nil, 2), 'an empty statement in a semilist is Nil';
is-deeply (;1), (Nil, 1), 'a semilist may open with an empty statement';
is-deeply (1;;), (1, Nil), 'a trailing empty statement before the last ;';
is-deeply (1;2;), (1, 2), 'the last ; still only terminates';
is $(;).elems, 0, 'a contextualizer holds statements: $(;) is empty';
is-deeply @(;), (), 'and so is @(;)';
{
    my $a = (;);
    is $a, Any, '(;) is a lone Nil';
}
{
    sub True'x { 5 }
    sub lazy'x { 6 }
    sub now'x { 7 }
    is True'x(), 5, 'True\'x is one identifier';
    is lazy'x(), 6, 'lazy\'x is one identifier';
    is now'x(), 7, 'now\'x is one identifier';
}
is (do if 1 { 2 } <=> 1), More, 'do if, then an infix that starts with <';
is (do if 0 { 2 } elsif 1 { 0 } <=> 1), Less, 'the same after an elsif';
is (do if 0 { 2 } <=> 1), Less, 'an if that ran no block is Empty';
{
    my @a is dynamic is default(1);
    is @a[0], 1, 'is dynamic beside is default';
    ok @a.VAR.dynamic, 'and the array is dynamic';
}
my @w is default(1) will enter { .push(42) };
is-deeply @w, [42], 'a will trait after is default';
