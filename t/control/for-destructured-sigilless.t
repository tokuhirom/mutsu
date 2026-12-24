use Test;

# A sigilless name in a `for` sub-signature is a term of the whole loop body,
# also inside a nested block or closure (#23564).

plan 14;

sub collect(&code) { my @got; code(@got); @got.join(" ") }

is collect(-> @got { for (1, 2), (3, 4) -> (\typ, $f) { do { @got.push: typ } } }), "1 3", "in a do block";
is collect(-> @got { for (1, 2), (3, 4) -> (\typ, $f) { @got.push: "{typ}$f" } }), "12 34", "in an interpolated block";
is collect(-> @got { for (1, 2), (3, 4) -> [\typ, $f] { @got.push: "{typ}$f" } }), "12 34", "in a bracketed signature";
is collect(-> @got { for (1, (2, 3)), (4, (5, 6)) -> (\a, (\b, \c)) { do { @got.push: a ~ b ~ c } } }),
    "123 456", "in a nested signature";
is collect(-> @got { for (1, 2, 3), (4, 5, 6) -> (\a, *@r) { @got.push: "{a}-{@r}" } }), "1-2 3 4-5 6", "beside a slurpy";
is collect(-> @got { for ((1, 2, 3),) -> (\a, |r) { do { @got.push: a, r.raku } } }), '1 \(2, 3)', "beside a capture";
is collect(-> @got { for ((1,),) -> (\a, \b = 4) { @got.push: "{a}{b}" } }), "14", "with a default";
is collect(-> @got { for ((1, 2),) -> (Int \a, $b) { @got.push: "{a}" } }), "1", "with a type";

{
    my @subs;
    for (1, 2), (3, 4) -> (\a, $b) { @subs.push: { a + $b } }
    is @subs.map({ $_() }).join(" "), "3 7", "each closure keeps its own";
}
{
    my \a = 7;
    is collect(-> @got { for ((1, 2),) -> (\a, $b) { do { @got.push: a } } }) ~ a, "17", "it hides an outer term";
    is collect(-> @got { for ((1, 2),) -> (\a, $b) { my $a = 5; do { @got.push: a, $a } } }), "1 5",
        "and is not the scalar of that name";
}
{
    my @a = [1, 2], [3, 4];
    for @a -> (\x, $y) { do { x = 9 } }
    is @a.raku, "[[9, 2], [9, 4]]", "it is the element";
    for ((1, 2),) -> (\x, $y) { throws-like { x = 9 }, X::Assignment::RO, "or a value, which is immutable" }
}
given (1, 2) -> (\a, $b) { is "{a}", "1", "in a given block" }
