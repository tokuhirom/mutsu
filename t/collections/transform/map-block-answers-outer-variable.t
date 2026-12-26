use v6;
use Test;

# A .map block that ends in a variable around it answers that variable's
# container.

plan 23;

{ my $k = 1; $_++ for (1, 2).map({ $k }); is $k, 3, 'a list source'; }
{ my $k = 1; my @a = 1, 2; $_++ for @a.map({ $k }); is $k, 3, 'an array source'; is-deeply @a, [1, 2], 'which stays'; }
{ my $k = 1; $_++ for (1..2).map({ $k }); is $k, 3, 'a range source'; }
{ my $k = 1; $_ = 7 for (1, 2).map({ $k }); is $k, 7, 'an assignment'; }
{ my $k = 1; for (1, 2).map({ $k }) -> $x is rw { $x++ }; is $k, 3, 'an `is rw` parameter'; }
{ my $k = 1; $_++ for (1, 2).map({ $k }).grep(*.so); is $k, 3, 'through .grep'; }
{ my ($a, $b) = 1, 2; $_++ for (1, 2).map({ $_ == 1 ?? $a !! $b }); is "$a $b", '2 3', 'a choice'; }
{ my ($a, $b) = 1, 2; $_++ for (1, 2).map({ if $_ == 1 { $a } else { $b } }); is "$a $b", '2 3', 'an if'; }
{ my $k = 5; my $s = (1, 2).map({ $k }).cache; $s.elems; $k = 6; is-deeply $s.List, (6, 6), 'a cached Seq shows the variable'; }
{ my $k = 5; my @a = (1, 2).map({ $k }); $k = 6; is-deeply @a, [5, 5], 'an array copies'; }
{ my $i = 0; my sub inc { $i++ }; is (1, 2, 3).map({ inc(); $i }).join(","), '1,2,3', 'a variable that a call changes'; }

{ my $k; is (1..Inf).map({ $k = $_ }).head(3).join(","), '1,2,3', '.head of an endless map that stores'; }
{ my $k; my @a = (1..Inf).map({ $k = $_ }).head(3); is-deeply @a, [1, 2, 3], 'into an array'; }
{ my $k; is (1..Inf).map({ $k = $_ }).skip(2).head(3).join(","), '3,4,5', 'after .skip'; }
{ my $k; is (1...*).map({ $k = $_ }).head(2).join(","), '1,2', 'a sequence'; }
{ my $k; is (1..Inf).map({ $k = $_ })[^3].join(","), '3,3,3', 'a slice reads them after the last call'; }
{ my $k = 1; $_++ for (1..Inf).map({ $k }).head(2); is $k, 3, '.head keeps the container'; }
{ is (1..Inf).map(* * 2).head(3).join(","), '2,4,6', 'plain values'; }

{ my $k = slip(1, 2); is-deeply (1, 2).map({ $k }).List, (1, 2, 1, 2), 'a Slip in the variable is spread'; }
{ my $k = Empty; is (1, 2).map({ $k }).elems, 0, 'also an empty one'; }
{ my ($k, $n) = 1, 0; my @a = (1..3).map({ NEXT $n++; $k }); is "@a[] $n", '1 1 1 3', 'NEXT runs'; }
{ my $k = 1; is-deeply (a => 1, b => 2).map({ $k }).List, (1, 1), 'pairs as elements'; }
