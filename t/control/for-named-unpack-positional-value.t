use Test;

# A `for` pointy block's `:value(@v)` unpacks a Pair's Positional value into
# the array's elements, as `:@value` does, even when the value is a hash
# element's itemized List (`%h.pairs`, `%h.sort`, #20270).

plan 6;

my %h = a => (1, 2, 3);
for %h.sort -> (:key($k), :value(@v)) {
    is $k, 'a', 'the key unpacks';
    is @v.elems, 3, ':value(@v) gets the elements of a sorted pair';
}
for %h.pairs -> (:value(@v), *%) {
    is-deeply @v.List, (1, 2, 3), 'and of a pair from .pairs';
}
for %h.pairs -> $p (:key($k), :value(@v)) {
    is @v.elems, 3, 'with a named outer parameter too';
}
for (a => (4, 5),) -> (:value(@v), *%) {
    is @v.elems, 2, 'a plain List value';
}
my %n = b => [7, 8, 9];
for %n.pairs -> (:value(@v), *%) {
    is @v.elems, 3, 'an itemized Array value';
}
