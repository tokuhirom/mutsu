use Test;

# The indices of a slice are read before its first element is assigned.

plan 7;

{ my @a = 2, 0, 4, 3, 1; @a[@a] = ^5; is-deeply @a, [1, 4, 0, 3, 2], 'an array as its own index' }
{ my @a = 0, 2, 1; @a[@a] = <a b c>; is-deeply @a, [<a c b>], 'with values that are no numbers' }
{ my @a = 3, 2, 0, 1; @a[@a] = @a; is-deeply @a, [0, 1, 2, 3], 'and with itself as the values' }
{ my @a = 0, 2, 1; @a[@a.sort] = <a b c>.map(*.self); is-deeply @a, [<a b c>], 'its elements, sorted' }
{ my @a = 2, 0, 1; @a[@a[0, 1, 2]] = @a.reverse; is-deeply @a, [0, 2, 1].map({ $_ }).Array.map({ $_ }).Array, 'a slice of it' }
{ my %h = a => [0, 1]; my @i := %h<a>; %h<a>[@i] = <x y>; is-deeply %h<a>, [<x y>], 'an array in a hash' }
{ my @k = <a b>; my %h; %h{@k} = 1, 2; is-deeply %h, { :1a, :2b }, 'keys of a hash' }
