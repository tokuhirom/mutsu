use v6;
use Test;

# A list marked `lazy` is `.is-lazy` until it was read to its end, whether or
# not it is finite: what needs all of its elements refuses it (#24388).

sub refuses($description, &code) {
    throws-like { sink code() }, X::Cannot::Lazy, $description;
}

plan 45;

# Numbers
refuses 'infix:<+>',    { (lazy ^2) + 1 };
refuses 'infix:<==>',   { 2 == (lazy ^2) };
refuses 'infix:«<=>»',  { (lazy ^2) <=> 2 };
refuses 'prefix:<->',   { -(lazy ^2) };
refuses 'infix:<x>',    { 'a' x (lazy ^2) };
refuses 'infix:<xx>',   { (1, 2) xx (lazy ^2) };
refuses 'infix:<xx> with an endless count', { (1, 2) xx (1 ... *) };
refuses '.sqrt',        { (lazy ^2).sqrt };
refuses '.floor',       { (1 ... *).floor };
refuses 'sqrt',         { sqrt(lazy ^2) };
{
    my @a = lazy ^2;
    refuses 'an array with a lazy tail in infix:<+>', { @a + 1 };
    refuses '.sqrt of an array with a lazy tail',     { @a.sqrt };
}

# Sets
refuses '.Set', { (lazy ^2).Set };
refuses '.Bag', { (lazy ^2).Bag };
dies-ok { (lazy ^2) (==) (0, 1) }, '(==)';
dies-ok { (0, 1) (<=) (lazy ^2) }, '(<=)';
ok 1 (elem) (^2).list, 'an eager list has its elements';
{
    my @a = lazy ^2;
    refuses '.Set of an array with a lazy tail', { @a.Set };
    refuses '.Bag of an array with a lazy tail', { @a.Bag };
    refuses '.classify of an array with a lazy tail', { @a.classify({ 1 }) };
    @a[5];
    is-deeply @a.Set, set(0, 1), 'an array read to its end is no longer lazy';
}

# Least and greatest
{
    my @a = lazy 2, 1;
    refuses 'max', { max(@a) };
    refuses 'min', { min(lazy 2, 1) };
    refuses '.min', { @a.min };
    refuses '.minmax', { @a.minmax };
    refuses '.max with a code object', { (lazy 2, 1).max(* + 1) };
}
refuses 'a lazy list of a range', { (1..3).lazy.max };
is (1..Inf).min, 1, 'an endless range has its least element';

# [...]
{
    my $ran = 0;
    my $a = [lazy gather { $ran++; take 1; take 2 }];
    is $ran, 0, '[lazy gather { }] does not run the gather';
    ok $a.is-lazy, 'and is lazy';
    is $a[0], 1, 'it has its first element';
    is $a[1], 2, 'and its second';
    is $a[2], Any, 'and no third';
    nok $a.is-lazy, 'it is not lazy once read to its end';
    is-deeply $a, $[1, 2], 'and then an Array of both';
}

# cmp reads as far as it needs
{
    my @a = lazy 1, 2;
    my @b = lazy 1, 2, 3;
    is-deeply @a cmp @b, Less, 'cmp of two lazy arrays of different length';
    my @n = 1 ... *;
    is-deeply @n cmp [1, 2], More, 'an endless array is longer';
    is-deeply [1, 2] cmp @n, Less, 'than a finite one';
    is-deeply (1 ... *) cmp (1, 3), Less, 'or differs from it';
    is-deeply [lazy 1, 3] cmp [lazy 1, 2, 3], More, 'cmp of two [lazy ...]';
}

# Junctions run their one list
ok 1 == any(lazy 0, 1), 'any of a lazy list has its elements';
nok 1 == all(lazy 0, 1), 'and so has all';

# .cache and .List
{
    my @a = lazy ^2;
    ok @a.cache =:= @a.cache, '.cache of an array is the array';
    isa-ok @a.cache, Array, 'and an Array';
}

nok infix:<^...>((1, { $_ + 2 }), 9).is-lazy, 'a sequence with an end is not lazy';
