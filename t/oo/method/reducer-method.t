use v6;
use Test;

# `.reducer` answers the routine that `[op]` reduces with (#23540).

plan 14;

sub named($op) { $op.reducer.name }

is named(&infix:<+>),   'METAOP_REDUCE_LEFT',     'a left-associative operator';
is named(&infix:<**>),  'METAOP_REDUCE_RIGHT',    'a right-associative operator';
is named(&infix:«=>»),  'METAOP_REDUCE_RIGHT',    'the pair constructor';
is named(&infix:<==>),  'METAOP_REDUCE_CHAIN',    'a chaining operator';
is named(&infix:<,>),   'METAOP_REDUCE_LIST', 'the comma';
is named(&infix:<Z>),   'METAOP_REDUCE_LISTINFIX', 'a list operator';
is named(&infix:<^^>),  'METAOP_REDUCE_LIST',      'exclusive or';

sub infix:<plus>($a, $b) { $a + $b }
sub infix:<pow>($a, $b) is assoc<right> { $a ** $b }
is named(&infix:<plus>), 'METAOP_REDUCE_LEFT',  'an operator of the program';
is named(&infix:<pow>),  'METAOP_REDUCE_RIGHT', 'one with its own associativity';
sub plain { }
is named(&plain), 'METAOP_REDUCE_LEFT', 'a routine that is no operator';

is &infix:<+>.reducer.(&infix:<+>)((1, 2, 3)), 6, 'the reducer reduces';
is &infix:<**>.reducer.(&infix:<**>)((2, 3, 2)), 512, '... from the right';
is-deeply &infix:<==>.reducer.(&infix:<==>)((1, 1, 2)), False, '... as a chain';

my $op = &infix:<*>;
is $op.reducer.($op)((2, 3, 4)), 24, 'an operator held in a variable';
