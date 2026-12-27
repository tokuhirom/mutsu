use v6;
use Test;

# `[=]` and `S=` are assignments of one item, whatever the target: a comma
# after the value is not part of it.

plan 14;

{ my @a; my $r = (@a [=] 1, 2); is-deeply $r, $([1], 2), '[=] to an array ends at the comma'; is-deeply @a, [1], '... which gets one item'; }
{ my @a; my $r = (@a S= 1, 2); is-deeply $r, $([1], 2), 'S= to an array ends at the comma'; is-deeply @a, [1], '... which gets one item'; }
{ my @a; @a S= (1, 2); is-deeply @a, [1, 2], 'a list in parentheses is assigned whole'; }
{ my %h; %h S= a => 1; is-deeply %h, { a => 1 }, 'S= to a hash takes a pair'; }
{ my %h; %h<a> [=] 3; is %h<a>, 3, '[=] to an element'; }
{ my ($a, $b); $a S= $b S= 3; is-deeply ($a, $b), (3, 3), 'S= chains'; }
{ my $r = (my @a [=] 1, 2); is-deeply $r, $([1], 2), '[=] in the declaration of an array'; }
{ my $r = (my @a S= 1, 2); is-deeply $r, $([1], 2), 'S= in the declaration of an array'; }
{ my $x [=] 5; is $x, 5, '[=] in the declaration of a scalar'; }
{ my $x = 5; $x S[-]= 2; is $x, 3, 'S[-]= over a built-in infix'; }
{ my $x = 5; $x S[max]= 9; is $x, 9, 'S[max]= over a word infix'; }
{ sub infix:<S=>($a, $b) { "$a|$b" }; is (1 S= 2), '1|2', 'a declared infix of that name wins'; }
