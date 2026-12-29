use Test;

# A list in a junction between braces is one key.

my %h = '1 2' => 'joined', 1 => 'one', 3 => 'three';
my $keys = any((1, 2), 3);
is %h{$keys}.gist, 'any(joined, three)', 'a read';
is (%h{$keys}:delete).gist, 'any(joined, three)', 'a delete';
is-deeply %h, %(1 => 'one'), 'only those keys are gone';
is (%h{any(1..2, 1)}).gist, 'any((Any), one)', 'a range is one key, too';

%h = :1a, :2b, :3c;
is (%h{any <a b>}:delete).gist, 'any(1, 2)', 'a delete of plain keys';
is-deeply %h, %(:3c), 'which are gone';
my $held = { :1a, :2b };
is ($held{all <a x>}:delete).gist, 'all(1, (Any))', 'a hash in a scalar';
is-deeply $held, { :2b }, 'its key is gone';
my @a = 5, 6, 7;
is (@a[any(0, 1)]:delete).gist, 'any(5, 6)', 'a delete of positions';
is-deeply (@a[0]:exists, @a[2]:exists), (False, True), 'which are holes';
my %typed{Any} = 1 => 2;
is %typed{any(1, 2)}.gist, 'any(2, (Any))', 'the keys of an object hash';
my %junctions{Mu} = 1 => 2;
is (%junctions{any(1, 2)}:delete).gist, '(Any)', 'whose key may be a junction itself';

done-testing;
