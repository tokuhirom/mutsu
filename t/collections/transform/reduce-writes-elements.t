use Test;

# https://github.com/tokuhirom/mutsu/issues/24594
# `.reduce`, `reduce` and `.produce` hand a combiner that writes its parameter
# the elements themselves.

plan 13;

{ my @a = 1,5,2; is @a.reduce(&[+=]), 8, '.reduce(&[+=]) answers the total';
  is-deeply @a, [8,5,2], '... and has written the first element' }
{ my @a = 1,5,2; reduce(&[+=], @a); is-deeply @a, [8,5,2], 'reduce(&[+=], @a)' }
{ my @a = 1,5,2; @a.reduce(-> \a, \b { a += b }); is-deeply @a, [8,5,2], 'a block with sigilless parameters' }
{ my @a = 1,5,2; my sub f($a is rw, $b) is rw { $a += $b }; @a.reduce(&f);
  is-deeply @a, [8,5,2], 'an is rw routine' }
{ my @a = 1,5,2; @a.reduce(-> $a is rw, $b { $a += $b }); is-deeply @a, [8,5,2], 'a block with an is rw parameter' }
{ my @a = 1,5,2; @a.produce(&[+=]).eager; is-deeply @a, [8,5,2], '.produce(&[+=])' }
{ my @a = 1,5,2; (@a[0,1]).reduce(&[+=]); is-deeply @a, [6,5,2], 'the slice of an array' }
{ my $x = 1; my $y = 2; ($x,$y).reduce(&[+=]); is $x, 3, 'a list of variables' }
{ my Int @a = 1,5,2; @a.reduce(&[+=]); is-deeply @a.List, (8,5,2), 'a typed array' }
{ my @a = 1,5,2; is @a.reduce(&[+]), 8, 'an operator that does not assign';
  is-deeply @a, [1,5,2], '... writes nothing' }
{ my @a = 1,5,2; is @a.produce(&[+]).List, (1,6,8), '.produce(&[+])' }
