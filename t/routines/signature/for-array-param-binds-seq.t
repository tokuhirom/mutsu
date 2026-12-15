use Test;

# A `for` loop's `@` parameter binds an item that holds a Seq as a signature
# `@` parameter does: through `.cache`, as a List, so `for @it` in the body
# iterates its elements (python::itertools' `product`).

plan 4;

my $s = ([0, 1] xx 3);
my @seen;
for ($s,) -> @it { for @it -> $r { @seen.push($r) } }
is @seen.elems, 3, 'inner for iterates the Seq elements';
is-deeply @seen[0], [0, 1], 'each element is the inner array';

my @iterables = [[0, 1],];
@iterables = (@iterables ==> map -> @it { @it xx 2 });
my @repeated;
for @iterables -> @it { for @it -> @r { @repeated.push(@r) } }
is @repeated.elems, 2, 'feed + map result binds element-wise';

my $n = 0;
for ($s,) -> @it { $n = @it.elems }
is $n, 3, '@it.elems sees the Seq elements';
