use Test;

# `for @a.sort { ... }` hands the block the element containers of @a, sorted.
# When the smallest element was the first of @a already, the loop took the
# array itself for its source and went through it unsorted.

plan 8;

my @seen;
my @y = 1, 3, 2;
for @y.sort { @seen.push: $_ }
is-deeply @seen, [1, 2, 3], 'the first element is the smallest';

@seen = ();
@seen.push($_) for @y.sort;
is-deeply @seen, [1, 2, 3], 'as a modifier';

my $wrong = 0;
for ^60 -> $i {
    my @list = (^8).map({ ($i * 7 + $_ * 5) % 11 - 5 });
    my @got;
    for @list.sort { @got.push: $_ }
    $wrong++ unless @got eqv [@list.sort];
}
is $wrong, 0, 'many lists, each in order';

my @w = 1, 4, 1, 3;
for @w.sort { $_ = $_ * 10 if $_ == 3 }
is-deeply @w, [1, 4, 1, 30], 'the topic is the element itself';

for @w.sort -> $v is rw { $v++ }
is-deeply @w, [2, 5, 2, 31], 'and so is an rw parameter';

my @kept;
for @w.sort { @kept.push: { $_ } }
@w[1] = 6;
is-deeply @kept.map({ .() }).List, (2, 2, 6, 31), 'a closure keeps the element it was given';

my @pairs;
for @w.sort -> $a, $b { @pairs.push: "$a-$b" }
is-deeply @pairs, ['2-2', '6-31'], 'two parameters take the sorted elements in turn';

my $x = 5;
my @bound;
@bound[0] := $x;
@bound[1] = 7;
@bound[2] = 6;
my @order;
for @bound.sort { @order.push: +$_; $_++ }
is-deeply (@order, @bound, $x), ([5, 6, 7], [6, 8, 7], 6), 'an array with a bound element';
