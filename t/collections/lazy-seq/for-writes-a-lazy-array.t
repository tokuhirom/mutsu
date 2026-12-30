use Test;

# A loop over an Array whose elements still come from a lazy source binds the
# element containers, as a loop over any other Array does, and takes from the
# source only what it reaches.

plan 33;

{
    my @v = lazy 1..4;
    for @v { $_ = 9 }
    is-deeply @v, [9, 9, 9, 9], 'the topic writes the elements';
}
{
    my @v = lazy 1..4;
    .++ for @v;
    is-deeply @v, [2, 3, 4, 5], 'a statement modifier';
    .++ for @v;
    is-deeply @v, [3, 4, 5, 6], 'and a second loop';
}
{
    my @v = lazy 1..4;
    for @v <-> $x { $x *= 2 }
    is-deeply @v, [2, 4, 6, 8], 'a <-> parameter';
    @v = lazy 1..4;
    for @v -> $x is rw { $x++ }
    is-deeply @v, [2, 3, 4, 5], 'an is rw parameter';
    @v = lazy 1..4;
    for @v -> Int $x is rw { $x++ }
    is-deeply @v, [2, 3, 4, 5], 'a typed is rw parameter';
    @v = lazy 1..4;
    for @v.list { $_++ }
    is-deeply @v, [2, 3, 4, 5], '.list of the array';
}
{
    my @v = 1..Inf;
    for @v { last if $++ > 2; $_ *= 2 }
    is-deeply @v[^5], (2, 4, 6, 4, 5), 'an endless source, left with last';
    ok @v.is-lazy, 'which stays lazy';
    @v[6] = 0;
    my $seen = 0;
    for @v { $seen++; last if $_ == 0 }
    is $seen, 7, 'an element stored ahead of the loop is seen';
}
{
    my $made = 0;
    my @v = lazy gather { for 1..4 { $made++; take $_ } };
    for @v { last if $_ == 2 }
    is $made, 2, 'the source makes only what the loop reaches';
    my @order;
    @v = lazy (1..3).map({ @order.push("make $_"); $_ });
    for @v { @order.push("body $_") }
    is @order.join(','), 'make 1,body 1,make 2,body 2,make 3,body 3', 'one element at a time';
    nok @v.is-lazy, 'an array read to its end is not lazy any more';
}
{
    my @v = lazy 1..4;
    my @seen;
    for @v { @v[2] = 50 if $_ == 1; @seen.push: +$_ }
    is-deeply @seen, [1, 2, 50, 4], 'the body stores into a later element';
    @v = lazy 1..4;
    @seen = ();
    for @v { @v = 7, 8 if $_ == 2; @seen.push: +$_ }
    is-deeply @seen, [1, 2, 3, 4], 'assigning the array leaves the loop its elements';
    is-deeply @v, [7, 8], 'and the array the new ones';
}
{
    my @v = lazy 1..4;
    my $r = @v;
    for @$r { $_++ }
    is-deeply @v, [2, 3, 4, 5], 'through a scalar';
    sub shifts(@p) { $_++ for @p; Nil }
    @v = lazy 1..4;
    shifts(@v);
    is-deeply @v, [2, 3, 4, 5], 'through an @ parameter';
    sub total(@p) { my $s = 0; for @p { $s += $_; last if $s > 10 }; $s }
    my @endless = 1..Inf;
    is total(@endless), 15, 'a routine that reads an endless array';
    is total(@endless), 15, 'and once more';
}
{
    my Int @v = lazy 1..4;
    dies-ok { for @v { $_ = "x" } }, 'the element type is checked';
    is @v[0], 1, 'and the element kept';
    my @scalars;
    my @w = lazy 1..2;
    for @w { @scalars.push: $_.VAR.^name }
    is-deeply @scalars, ['Scalar', 'Scalar'], 'the topic is the Scalar of the element';
}
{
    my @v = 1..Inf;
    my @g = lazy gather { for @v { $_++; take +$_ } };
    is-deeply @g[^3], (2, 3, 4), 'a loop inside a gather';
    is-deeply @v[^5], (2, 3, 4, 4, 5), 'which wrote only what was taken';
    is-deeply @g[^5], (2, 3, 4, 5, 6), 'and goes on later';
    is-deeply @v[^6], (2, 3, 4, 5, 6, 6), 'over the same array';
}

# The parameter types of a loop over a lazy source.
{
    my @v = lazy 1..4;
    throws-like { for @v -> Str $x { } }, X::TypeCheck::Binding, 'a lazy array';
    throws-like { for (1..*).map(* + 0) -> Str $x { last } }, X::TypeCheck::Binding, 'an endless map';
    my @got;
    throws-like { for lazy gather { take 1; take 'a' } -> Int $x { @got.push($x) } },
        X::TypeCheck::Binding, 'a gather';
    is-deeply @got, [1], 'at the element that does not fit';
    throws-like { for @v -> Int $x, Str $y { } }, X::TypeCheck::Binding, 'two parameters';
    my @names;
    for (1..*).map(* + 0) -> Str() $x { @names.push($x); last }
    is-deeply @names, ['1'], 'a coercion';
}
