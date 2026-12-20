use Test;

# `@a[*-k]` and `@a[^(*-k)]` read a plain array without building the
# WhateverCode closure; every other shape keeps the closure. Both must agree.

plan 17;

my @a = <a b c d>;
is @a[*-1], 'd', '*-1 is the last element';
is @a[*-4], 'a', '*-4 is the first element of four';
is @a[*-0].raku, 'Any', '*-0 is one past the end';
nok (try @a[*-5]).defined, 'a negative effective index fails';
is-deeply @a[^(*-1)], ('a', 'b', 'c'), '^(*-1) drops the last element';
is-deeply @a[^(*-1)].reverse.List, ('c', 'b', 'a'), 'and reverses';

my @empty;
is-deeply @empty[^(*-1)], (), '^(*-1) of an empty array is empty';

my $list = (1, 2, 3);
is $list[*-1], 3, 'a List in a scalar';

my @shaped[3] = 1, 2, 3;
is @shaped[*-1], 3, 'a shaped array';

my @lazy = (1 ... *);
nok (try @lazy[*-1]).defined, 'a lazy array still refuses *-1';

sub last-of(@c) { my $x = @c[*-1]; $x }
is last-of([1, 2, 7]), 7, 'an array parameter';

class C { method m(@c, $v) { my $p = Pair.new(@c[*-1], $v); $p } }
is C.m(<x y z>, 1), (z => 1), 'an argument in a method';

sub pre(@c) { my @r; for @c[^(*-1)].reverse -> $c { @r.push: $c }; @r }
is-deeply pre(<p q r s>), [<r q p>], 'a loop over a reversed prefix';

my @w = <a b c d>;
@w[*-1] = 'Z';
is-deeply @w, [<a b c Z>], 'an element store';
@w[^(*-3)] = 'Q';
is-deeply @w, [<Q b c Z>], 'a slice store';

{
    sub infix:<->($, $) { 0 }
    is @a[*-1], 'a', 'a lexical infix:<-> is honoured';
}

class Hot {
    method last(@c) { my $x = @c[*-1]; $x }
    method init(@c) { my @p = @c[^(*-1)]; @p.elems }
}
my @hot = <a b c>;
my ($ok-last, $ok-init) = 0, 0;
for ^500 { $ok-last++ if Hot.last(@hot) eq 'c'; $ok-init++ if Hot.init(@hot) == 2 }
is "$ok-last $ok-init", '500 500', 'a hot method reads the same every call';
