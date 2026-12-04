use Test;

# A pointy block's `@` named sub-parameter (`:@value`, `:value(@v)`) BINDS
# the value, as a signature parameter does (#20272): it aliases an Array and
# refuses a value that is not Positional.

plan 6;

my %h = a => [1, 2];
for %h.pairs -> (:key($k), :value(@v)) {
    @v.push(3);
}
is-deeply %h<a>, [1, 2, 3], ':value(@v) aliases the hash element Array';

my %g = a => [1, 2];
for %g.pairs -> (:@value, *%) {
    @value.push(4);
}
is-deeply %g<a>, [1, 2, 4], ':@value aliases it too';

throws-like { for (a => 5,) -> (:value(@v), *%) { } }, Exception,
    message => /'expected Positional but got Int (5)'/,
    ':value(@v) refuses an Int';

my %l = a => (1, 2, 3);
for %l.pairs -> (:value(@v), *%) {
    is @v.elems, 3, 'an itemized List binds by its elements';
}

my %d = dists => (42,);
for (%d,) -> % (:@dists) {
    is @dists[0], 42, 'a one-element List unpacked from a Hash';
}

for (x => (1, 2).Seq,) -> (:value(@x), *%) {
    is @x.elems, 2, 'a Seq binds through its cache';
}
