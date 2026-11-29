use Test;

# A named parameter of a loop over an array is bound and marked readonly
# afresh for every item, from a name the loop resolves once.

plan 7;

{
    my @a = 1, 2, 3;
    my $refused = 0;
    for @a -> $x {
        $x = 10;
        CATCH { default { $refused++ } }
    }
    is $refused, 3, 'every item of the loop refuses an assignment to its parameter';
    is-deeply @a, [1, 2, 3], 'the refused assignments left the source alone';
}

{
    my @objs = (1, 2, 3).map: -> $n { $n * 2 };
    my @seen;
    for @objs -> $o { @seen.push: $o.Str ~ '!' }
    is-deeply @seen, ['2!', '4!', '6!'], 'a method call on the parameter sees each item';
}

{
    my $x = 'outer';
    my @a = <a b>;
    my @got;
    for @a -> $x { @got.push: $x.uc }
    is-deeply @got, ['A', 'B'], 'the parameter shadows a same-named outer variable';
    is $x, 'outer', 'the outer variable is back after the loop';
}

{
    my @bags = bag(<a a b>), bag(<c>);
    my @types;
    for @bags -> %b { @types.push: %b.^name }
    is-deeply @types, ['Bag', 'Bag'], 'a %-parameter keeps each QuantHash item as is';
    my $total = 0;
    for @bags -> %b { $total += %b.total }
    is $total, 4, 'every iteration binds its own QuantHash';
}
