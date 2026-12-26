use v6;
use Test;

# The block of .deepmap, .duckmap and .nodemap gets the containers of the
# elements: it can write them, and what it builds can share them.

plan 25;

{ my @a = 1, 2; my @r = @a.deepmap({ ($_, 1) }); @r[0][0] = 9; is-deeply @a, [9, 2], 'deepmap: a list of $_ shares the element'; }
{ my @a = 1, 2; my @r = @a.duckmap({ ($_, 1) }); @r[0][0] = 9; is-deeply @a, [9, 2], 'duckmap'; }
{ my @a = 1, 2; my @r = @a.nodemap({ ($_, 1) }); @r[0][0] = 9; is-deeply @a, [9, 2], 'nodemap'; }
{ my @a = 1, [2, 3]; my @r = @a.deepmap({ ($_, 0) }); @r[1][0][0] = 9; is-deeply @a, [1, [9, 3]], 'an element of a nested array'; }
{ my %h = a => 1; my $r = %h.deepmap({ ($_,) }); $r<a>[0] = 7; is-deeply %h, {a => 7}, 'a hash, deepmap'; }
{ my %h = a => 1; my $r = %h.duckmap({ ($_,) }); $r<a>[0] = 7; is-deeply %h, {a => 7}, 'duckmap'; }
{ my %h = a => 1; my $r = %h.nodemap({ ($_,) }); $r<a>[0] = 7; is-deeply %h, {a => 7}, 'nodemap'; }
{ my @a = 1, 2; my $r = @a.nodemap({ $_ }); $r[0] = 5; is-deeply @a, [5, 2], 'nodemap answers a List of what the block did'; }
{ my @a = 1, 2; my $r = @a.deepmap({ $_ }); $r[0] = 5; is-deeply @a, [1, 2], 'deepmap an Array of its own'; }
{ my @a[2] = 1, 2; my @r = @a.deepmap({ ($_, 1) }); @r[0][0] = 9; is @a[0], 9, 'a shaped array'; }

{ my @a = 1, 2; @a.duckmap({ $_++ }); is-deeply @a, [2, 3], 'duckmap: $_++ writes the element'; }
{ my @a = 1, 2; @a.nodemap({ $_++ }); is-deeply @a, [2, 3], 'nodemap'; }
{ my %h = a => 1; %h.duckmap({ $_++ }); is-deeply %h, {a => 2}, 'duckmap on a hash'; }
{ my %h = a => 1; %h.nodemap({ $_++ }); is-deeply %h, {a => 2}, 'nodemap on a hash'; }
{ my @a = 1, [2, 3]; @a.duckmap(-> Int $x is rw { $x++ }); is-deeply @a, [2, [3, 4]], 'an `is rw` parameter'; }

{ my @a = 1, 2; my @c; @a.deepmap({ @c.push: -> { $_ = 9 } }); @c[1](); is-deeply @a, [1, 9], 'a closure keeps the element'; }
{ my @a = 1, 2; my $r; @a.deepmap({ $r := $_ }); $r = 6; is-deeply @a, [1, 6], 'and so does a binding'; }
{ my @a = 1, 2; my @c; @a.deepmap({ @c.push: $_ }); @c[0]++; is-deeply @a, [1, 2], 'a push copies'; }

{ my Int @a = 1, 2; throws-like { @a.deepmap({ $_ = "x" }) }, X::TypeCheck, 'the element type is checked'; is @a.join(","), '1,2', 'and nothing is stored'; }
{ my Int @a = 1, 2; @a.deepmap({ $_ = 7 }); is @a.join(","), '7,7', 'a value of the type is'; }

dies-ok { (1, 2).nodemap({ $_++ }) }, 'the items of a List have no container';
dies-ok { my $x = 5; $x.nodemap({ $_++ }) }, 'nor does a single value';
{ my @a = 1, 2; is-deeply @a.deepmap(* + 1), [2, 3], 'a block that only reads'; is-deeply @a, [1, 2], 'leaves the array'; }
