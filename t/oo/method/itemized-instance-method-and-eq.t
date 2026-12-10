use Test;

# An object held in a `$` container (`$(...)`, `.item`, an attribute stored
# through `(my $ = $value)`) is the same object to its methods and to `eq`
# (#20924).

plan 8;

class F { method raku { "F!" }; method gist { "f-gist" } }
is F.new.item.raku, 'F!', '.item keeps the class\'s own raku';
is $(F.new).gist, 'f-gist', '$(...) keeps the class\'s own gist';

is $(Buf.new(1, 2)).raku, 'Buf.new(1,2)', 'an itemized Buf renders as a Buf';
ok $(Buf.new(1, 2)) eq Buf.new(1, 2), 'an itemized Buf compares bytewise with eq';
nok Buf.new(1, 2) ne $(Buf.new(1, 2)), 'and with ne, on either side';

class Q { has Buf $.d is rw }
my $q = Q.new;
Q.^attributes[0].set_value($q, (my $ = Buf.new(1, 2, 3)));
ok $q.d eq Buf.new(1, 2, 3), 'a Buf stored through set_value with a container compares';

my $x = $(F.new);
is $x.VAR.^name, 'Scalar', '.VAR still sees the container';

class It does Iterable { method iterator { (1, 2).iterator } }
is (0, $(It.new), 3).flat.elems, 3, 'an itemized Iterable still does not flatten';
