use v6;
use Test;

# `my (:$x, :$y) := …` binds the right-hand side to the list as a signature
# (#23585).

plan 33;

{
    my (:$x, :$y) := \(x => 1, y => 2);
    is "$x $y", '1 2', 'named elements of a Capture';
    throws-like { $x = 5 }, Exception, 'are read-only';
}
{
    my (:$key, :$value) := (a => 1);
    is "$key $value", 'a 1', 'the attributes of a Pair';
    my (:key($k), :value($v)) := (b => 2);
    is "$k $v", 'b 2', 'under other names';
}
{
    my (:$a, :$b = $a + 1) := \(a => 3);
    is $b, 4, 'a default sees the elements before it';
    my (:$c) := \();
    is-deeply $c, Mu, 'an absent untyped element is a Mu';
    my (Int :$d) := \();
    is-deeply $d, Int, 'an absent typed one its type';
}
{
    my ($a, :$b, *%rest) := \(1, b => 2, c => 3);
    is "$a $b", '1 2', 'positional and named elements';
    is-deeply %rest, { c => 3 }, 'a slurpy hash takes the other named arguments';
    my ($p, *%h) := \(1, q => 2);
    is-deeply %h, { q => 2 }, '... also after positional elements only';
    my ($f, *@r, :$n) := \(1, 2, 3, n => 4);
    is-deeply @r, [2, 3], 'a slurpy array beside a named element';
    is $n, 4, '... and that element';
}
{
    my (|c) := \(1, a => 2);
    is-deeply c, \(1, a => 2), 'a capture parameter';
    my (:$a, |d) := \(a => 1, b => 2);
    is-deeply d, \(b => 2), '... takes what the named elements leave';
    my $q = 'outer';
    my (\q, :$z) := \(4, z => 2);
    is q, 4, 'a sigilless element beside a named one';
    is $q, 'outer', '... is not the scalar of that name';
}
{
    my (:@a, :%h) := \(a => [1, 2], h => { x => 1 });
    @a.push(3);
    is-deeply @a, [1, 2, 3], 'a named array';
    is %h<x>, 1, 'a named hash';
    my (:p([$a, $b])) := \(p => [1, 2]);
    is "$a $b", '1 2', 'a sub-signature';
    my ($i, ($j, $k), :$l) := \(1, (2, 3), l => 4);
    is "$i $j $k $l", '1 2 3 4', 'a nested group beside a named element';
}
{
    my (:$a is copy = 3) := \();
    $a++;
    is $a, 4, 'is copy can be assigned';
    my $v = 1;
    my ($b is copy, $c) := ($v, 2);
    $b = 9;
    is "$b $v", '9 1', '... in a positional list too';
    my (:$x! is rw) := \(x => $v);
    $x = 5;
    is $v, 5, 'is rw binds the container';
}
{
    sub f() { my (:$a, :$b = 3) := \(a => 1); -> { $a + $b } }
    is f()(), 4, 'a closure sees the elements';
    is (gather for ^2 -> $i { my (:$a) := \(a => $i); take $a }).join(','), '0,1',
        'each run of a block binds anew';
    my (:$m, :$n) := \(m => 1, n => 2) if 1;
    is "$m $n", '1 2', 'under a statement modifier';
    is (my (:$s, :$t) := \(s => 1, t => 2)).raku, ':(:$s, :$t)', 'the value is the signature';
}

throws-like { my (:$a) := \(b => 1) }, Exception, message => /b/, 'an unexpected named argument';
throws-like { my (:$a!) := \() }, Exception, message => /a/, 'a missing required one';
throws-like { my (Str :$a) := \(a => 3) }, X::TypeCheck::Binding, 'a value of another type';
throws-like { my (:$a where * > 3) := \(a => 1) }, Exception, 'a failed where clause';
throws-like { my ($a, :$b) := (1, 2) }, Exception, message => /'Too many positionals'/, 'too many positionals';
throws-like 'my (:$x is rw) := \(x => 1)', X::Trait::Invalid, 'is rw on an optional element';
