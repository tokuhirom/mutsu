use Test;

# https://github.com/tokuhirom/mutsu/issues/23611
# `(a += 1)`, `\a` a sigilless variable, answers the container `a` is bound to.

plan 9;

{ my $x = 1; my \a := $x; (a += 1) = 9; is $x, 9, '(a += 1) = 9' }
{ my $x = 1; my \a := $x; my \r = do { a += 1 }; r = 9; is $x, 9, 'the last value of a do block' }
{ my $x = 1; my \r = (-> \a { a += 1 })($x); r = 9; is $x, 9, 'the last value of a block' }
{ my $x; my \a := $x; (a //= 3) = 4; is $x, 4, '(a //= 3) = 4' }
{ my $x = 1; my \a := $x; my $v = (a += 1); $v = 9; is $x, 2, 'an assignment copies the value' }
{ my @a = 1,2; for @a -> \e { (e += 1) = 9 }; is-deeply @a, [9,9], 'the elements of a loop' }
{ my @a = 1,2; $_ = 0 for @a.map(-> \e { e += 1 }); is-deeply @a, [0,0], 'the elements a .map block answers' }
{ my $x = 1; sub f(\a) is rw { a += 1 }; f($x) = 9; is $x, 9, 'an is rw routine' }
{ my $x = 1; sub g(\a) { a += 1 }; my $y := g($x); is $y, 2, 'a routine that is not is rw' }
