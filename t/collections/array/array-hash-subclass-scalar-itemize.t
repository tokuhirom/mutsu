use Test;

# An Array/Hash subclass instance stored in a `$` scalar records its
# itemization, so `.raku` renders the container; one stored in an `@` array
# does not. The store probes the instance for its Array/Hash backing storage
# on every scalar store of any instance.

plan 5;

class A is Array { }
class H is Hash { }
class P { has $.x }

my $a = A.new(1, 2);
is $a.raku, '$[1, 2]', 'an Array subclass in a $ scalar is itemized';

my $h = H.new;
$h<k> = 1;
is $h.raku, '${:k(1)}', 'a Hash subclass in a $ scalar is itemized';

my @b = A.new(3);
is @b.raku, '[3]', 'an Array subclass assigned to an @ array is not';

my $p = P.new(x => 1);
is $p.raku, 'P.new(x => 1)', 'a plain instance in a $ scalar renders as itself';
my $q = $p;
ok $q === $p, 'storing an instance into another scalar keeps its identity';
