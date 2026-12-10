use Test;

# #20875: the variable a `my` declaration declares is in its own scope's pad
# while the initializer runs (#15607), but the `MY::` of a block nested in the
# initializer is that block's pad, which does not hold it.

plan 5;

{
    my @before = MY::.keys;
    my @after = do { MY::.keys };
    is-deeply (@after (-) @before), Set.new, 'do-block MY:: in an initializer adds nothing';
}

{
    my @inner = do { my $y; MY::.keys };
    ok '@inner' ∉ @inner, 'the declared variable is not in the nested block pad';
    ok '$y' ∈ @inner, 'the nested block pad holds its own lexical';
}

{
    my @own = MY::.keys;
    ok '@own' ∈ @own, 'a direct MY:: read in the initializer still lists the declared variable';
}

{
    my %h = MY::.keys.map({ $_ => 1 });
    ok %h<%h>:exists, 'the same holds for a hash declaration';
}
