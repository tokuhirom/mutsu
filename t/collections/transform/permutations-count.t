use Test;

# However many permutations there are, they are counted without making them.
# Reading those of more than 20 things is refused.

plan 11;

is (^21).permutations.elems, 51090942171709440000, 'of a Range';
is (1..22).List.permutations.elems, 1124000727777607680000, 'of a List';
my @a = ^21;
is @a.permutations.elems, 51090942171709440000, 'of an Array';
is permutations(23).elems, 25852016738884976640000, 'permutations(23)';
is permutations(@a).elems, 51090942171709440000, 'permutations(@a)';
is +(^21).permutations, 51090942171709440000, 'as a number';
ok ?(^21).permutations, 'there are some';
for { (^21).permutations.head(1).eager }, { (^21).permutations.eager }, { permutations(21)[0] } -> &read {
    throws-like &read, X::AdHoc, message => 'Cowardly refusing to permutate more than 20 elements, tried 21';
}
is-deeply permutations(20)[1], (|(^18), 19, 18), 'those of 20 can be read';
