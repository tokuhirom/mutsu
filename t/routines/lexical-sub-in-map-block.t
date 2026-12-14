use Test;

plan 6;

# A map/grep/first block that declares a named sub runs through the
# per-call path, as a direct call of the block does (#22081).

sub top { "top" }

is-deeply (1,).map({ sub top { "inner" }; top() }).List, ("inner",),
    'a map block sub shadows a unit routine of the same name';
is top(), "top", 'the unit routine is intact after the map';

my @sib = (1, 2).map(-> $n { my $k = $n; sub base { $k }; sub outer { base() * 10 }; &outer });
is-deeply @sib.map({ $_() }).List, (10, 20),
    'an escaped map-block sub calls the sibling of its own call';

is-deeply (1, 2).grep({ sub top { "inner" }; top() eq "inner" }).List, (1, 2),
    'a grep block sub shadows a unit routine';
is (1,).first({ sub top { "inner" }; top() eq "inner" }), 1,
    'a first block sub shadows a unit routine';

is-deeply (1, 2).map(-> $x { sub tw { $x * 3 }; tw() }).List, (3, 6),
    'each map call sees its own element in its sub';
