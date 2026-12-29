use Test;

# A store below a key of a list is refused: a list has no elements by key.

plan 15;

sub refused(&code, $type, $desc) {
    throws-like &code, X::AdHoc,
        message => "Type $type does not support associative indexing.", $desc;
}

my $l = (1, 2);
refused { $l<a>[1] = 3 }, 'List', 'a List in a variable';
is-deeply $l, (1, 2), '... stays as it is';
my @a = 1, 2;
refused { @a<x>[1] = 3 }, 'Array', 'an array';
refused { @a<x>[1] += 3 }, 'Array', '... with an operator';
is-deeply @a, [1, 2], '... stays as it is';
my @rows = [1, 2], [3, 4];
refused { @rows.tail<x>[1] = 9 }, 'Array', 'an array a method answers';
refused { @rows[1]<x>[1] = 9 }, 'Array', 'a row';
is-deeply @rows, [[1, 2], [3, 4]], '... stays as it is';
my $r = 1 .. 3;
refused { $r<a>[1] = 3 }, 'Range', 'a Range';
class Keyed is Array { method AT-KEY($k) { self[0] } }
my $k = Keyed.new([1, 2], 3);
lives-ok { $k<a>[1] = 5 }, 'an Array with an AT-KEY of its own';
is-deeply $k[0], [1, 5], '... is asked for the element';
my %h = a => [1, 2], b => (3, 4);
refused { %h<a><x>[1] = 9 }, 'Array', 'an array in a hash';
refused { %h<b><x>[1] = 9 }, 'List', 'a List in a hash';
is-deeply %h, (my % = a => [1, 2], b => (3, 4)), '... both stay as they are';
class Rows { has @.r = [1, 2],; method store { @!r[0]<x>[1] = 9 } }
refused { Rows.new.store }, 'Array', 'a row of an attribute';
