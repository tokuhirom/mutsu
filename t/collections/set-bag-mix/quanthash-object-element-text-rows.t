use Test;

# ADR-11276 §9.248: a Set/Bag/Mix holding an object element renders it through
# the element's own `Str` (a Set's `Str`) or `gist` (the rest), by every call
# route, and two distinct elements that render alike stay two entries.

plan 13;

class E { method Str { 'e-str' }; method gist { 'e-gist' } }

my $s = set(E.new);
is $s.Str, 'e-str', 'Set.Str calls the element Str';
is $s.gist, 'Set(e-gist)', 'Set.gist calls the element gist';
is $s.Stringy, 'e-str', 'Set.Stringy is its Str';
is ~$s, 'e-str', 'prefix ~';
is "[$s]", '[e-str]', 'interpolation';

my $m = 'gist';
is $s."$m"(), 'Set(e-gist)', 'gist through a dynamic name';
$m = 'Str';
is $s."$m"(), 'e-str', 'Str through a dynamic name';

my $b = bag(E.new, E.new);
is $b.Str, 'e-gist e-gist', 'two distinct elements stay two entries in Str';
is $b.gist, 'Bag(e-gist e-gist)', '... and in gist';
is $b.elems, 2, 'the bag keeps both elements';

my $e = E.new;
is bag($e, $e).Str, 'e-gist(2)', 'one element twice is one weighted entry';

my %sh is SetHash = E.new;
is %sh.Str, 'e-str', 'a SetHash';
is set(<a b>).Str.words.sort.join(','), 'a,b', 'plain elements are unchanged';
