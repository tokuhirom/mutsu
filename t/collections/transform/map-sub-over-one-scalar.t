use Test;

# `map BLOCK, $x` runs over the container of `$x`, so a write to the topic
# reaches it; `grep` and `first` do the same (#23413).

plan 19;

{ my $x = 1; my @r = map { $_++ }, $x; is $x, 2, '`map`'; is-deeply @r, [1], '... and its value' }
{ my $x = 1; my @r = map({ $_ = 7 }, $x); is $x, 7, '`map(...)`' }
{ my $x = 1; my @r = map -> $a is rw { $a++ }, $x; is $x, 2, 'an `is rw` parameter' }
{ my $x = 1; my @r = map *++, $x; is $x, 2, 'a WhateverCode' }
{ my $x = 'ab'; my @r = map { s/a/2/ }, $x; is $x, '2b', '`s///`' }
{ my $x = 1; my @r = grep { $_++ }, $x; is $x, 2, '`grep`' }
{ my $x = 1; my $r = first { $_++ }, $x; is $x, 2, '`first`' }
{ my @a = 1, 2; my @r = map { $_ = 7 }, @a[0]; is-deeply @a, [7, 2], 'an array element' }
{ my %h = a => 1; my @r = map { $_ = 7 }, %h<a>; is-deeply %h, {a => 7}, 'a hash element' }
{ my %h; my @r = map { 1 }, %h<a>; is-deeply %h, {}, 'reading a missing element creates nothing' }

{ my $x = [1, 2]; my @r = map { $_ = 7 }, @$x; is-deeply $x, [7, 7], 'the elements of `@$x`' }
{ my $x := [1, 2]; my @r = map { $_ = 7 }, $x; is-deeply $x, [7, 7], 'the elements of an Array bound to `$x`' }

{ my $s = [1, 2, 3]; is (map { 1 }, $s).elems, 1, 'an Array in `$s` is one item' }
{ my $s = 1..3; is (map { 1 }, $s).elems, 1, 'a Range too' }
{ my $s = (1, 2, 3).Seq; is (map { 1 }, $s).elems, 3, 'a Seq is a list' }

sub refused($x) { my @r = map { $_++ }, $x }
dies-ok { refused(1) }, 'a read-only parameter is refused by `map`';
sub refused-grep($x) { my @r = grep { $_++ }, $x }
dies-ok { refused-grep(1) }, '... and `grep`';

my $seen = 0;
{ my $x = 5; my $s = map { $seen = $_ }, $x; is $seen, 0, '`map` still runs when it is read'; $s.eager }
