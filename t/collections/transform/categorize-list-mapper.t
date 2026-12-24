use Test;

plan 14;

# A mapper that is a list is indexed by each element.
is (0, 1).classify((1, 2).map({ 'a' }).List)<a>, (0, 1), 'a List of a map as mapper';
is (0, 1).classify((1, 2).map({ 'a' }))<a>, (0, 1), 'a Seq of a map as mapper';
is (0, 1).classify((5, 6).Seq).keys.sort, (5, 6), 'a Seq as mapper';
is (0, 1).classify((5, 6).grep(* > 4)).keys.sort, (5, 6), 'a grep as mapper';
is (0, 1).classify(5 .. 9).keys.sort, (5, 6), 'a Range as mapper';
is (0, 1).classify((1 .. *).map(* % 1)){0}, (0, 1), 'an endless mapper';
is (0, 1).categorize((1, 2).map({ 'a', 'b' }).List)<b>, (0, 1), 'categorize takes a List of a map';

# What a miss gives
is-deeply (0, 7).classify((1, 2)).keys.grep(!*.defined).head, Nil, 'a miss in a List is Nil';
is-deeply (0, 7).classify([1, 2]).keys.grep(!*.defined).head, Any, 'a miss in an Array is Any';

# A List made by .map(...).List is a List of its own.
{
    my $l = (1, 2).map({ $_ }).List;
    nok (1, 2).List === $l, 'it is not another List with equal elements';
    nok $l === (1, 2), '... from either side';
    ok $l === $l, 'it is itself';
    my @y := $l;
    ok @y === $l, '... also bound to an array variable';
    ok $l eqv (1, 2), 'it is eqv to that List';
}
