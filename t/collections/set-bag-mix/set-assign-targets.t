use Test;

# https://github.com/tokuhirom/mutsu/issues/24594
# `(|)=` and the other set assignments write whatever `+=` writes.

plan 20;

{ my $a = 1; (($a (|)= 2) (|)= 3); is-deeply $a, set(1,2,3), '(($a (|)= 2) (|)= 3)' }
{ my $a = 1; (($a ∪= 2) ∪= 3); is-deeply $a, set(1,2,3), '(($a ∪= 2) ∪= 3)' }
{ my $a = set(1,2,3); ($a (-)= 1) (-)= 2; is-deeply $a, set(3), '($a (-)= 1) (-)= 2' }
{ my $a = 1; my $b = 2; (0 ?? $a !! $b) (|)= 3; is-deeply $b, set(2,3), 'an arm of a conditional'; is $a, 1, '... not the other' }
{ my $a = 1; ($a) (|)= 3; is-deeply $a, set(1,3), 'in parentheses' }
{ my $a = 1; sub l() is rw { $a }; l() (|)= 3; is-deeply $a, set(1,3), 'what an rw routine returns' }
{ my $a = 1; ($a = 2) (|)= 3; is-deeply $a, set(2,3), 'an assigned variable' }
{ my $a = 1; ($a += 2) (|)= 4; is-deeply $a, set(3,4), 'after a += ' }
{ my @a = 1,2; (@a[0] = 4) (|)= 3; is-deeply @a[0], set(3,4), 'an assigned element' }
{ my %h; (%h<a> (|)= 3) (|)= 4; is-deeply %h<a>, set(3,4), 'an element twice' }
{ (my $z = 4) (|)= 3; is-deeply $z, set(3,4), 'a declaration' }
{ my @a; my $i = 0; @a[$i++] (|)= 3; is $i, 1, 'a subscript is evaluated once' }
{ my $a = 1; { temp $a (|)= 2; is-deeply $a, set(1,2), 'temp $a (|)= 2' }; is $a, 1, '... is undone' }
{ my @a = 7,2; { temp @a[0] mod= 4; is @a[0], 3, 'temp @a[0] mod= 4' }; is @a[0], 7, '... is undone' }
{ my $a = 1; my $b = 2; &infix:<R+=>($a, $b); is "$a $b", '1 3', '&infix:<R+=> writes its second operand' }
{ my $a = 1; my $b = 2; my &f = &infix:<R~=>; f($a, $b); is "$a $b", '1 21', '&infix:<R~=>' }
{ my $a = 1; my $r := ($a (|)= 2); $r = 9; is $a, 9, 'the assignment answers the container' }
