use Test;

# A Range whose endpoint is a user object doing `Real` keeps the object as
# its endpoint and iterates through the object's `.Bridge` (#20783).

plan 9;

class EC does Real { has $.n; method Bridge() { $.n.Bridge } }
my $l = EC.new(n => 2);

is-deeply (0..^$l).list, (0, 1), '0..^$obj lists through .Bridge';
is (1..$l).elems, 2, '1..$obj counts through .Bridge';
is-deeply (0..EC.new(n => 2.5)).list, (0, 1, 2), 'a fractional end stops below it';

my @from = ($l..3).list;
is @from.elems, 2, '$obj..3 has two elements';
ok @from[0] ~~ EC && @from[0].n == 2, 'the start object is the first element';
is-deeply @from[1], 3e0, 'its successor is .Bridge + 1';

my @seen;
for ^$l -> $i { @seen.push($i) }
is-deeply @seen, [0, 1], 'for ^$obj iterates through .Bridge';

is-deeply (^$l).map(* + 1).list, (1, 2), 'a list method sees the elements';
ok (^$l).max === $l, 'the endpoint stays the object';
