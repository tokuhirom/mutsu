use Test;

# #22962, part 5: `my (...)` groups written as a full signature, which
# rakudo 2026.11 parses: it declares the signature's variables and
# list-assigns to them in order. Expectations are rakudo's.

plan 13;

{ my (**@a) = 1, 2; is-deeply @a, [1, 2], '**@a' }
{ my (+@a) = 1; is-deeply @a, [1], '+@a' }
{ my (:$a!) = 1; is $a, 1, 'a required named variable' }
{ my ($a!) = 1; is $a, 1, 'a required positional variable' }
{ my (|c) = 1; is c, 1, 'a capture variable' }
{ my ([$a, $b]) = 1; is $a, 1, 'an unpacked sub-signature' }
{ my (\a is raw) = 1; is a, 1, 'a sigilless raw variable' }
{ my (:a($b)) = 5; is $b, 5, 'a renamed named variable declares the inner one' }
{ my ($a --> Int) = 1; is $a, 1, 'a return type' }
{ my ((:$b, :$c)) = 1; is $b, 1, 'a nested group of named variables' }
{ my ($v, $w) of Int; is $v, Int, 'of after the group types every variable' }
{ my ($v, $w) does Positional; pass 'does after the group' }
{ my ($v, $w) will begin { 1 }; pass 'will after the group' }
