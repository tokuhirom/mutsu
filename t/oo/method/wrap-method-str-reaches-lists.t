use Test;

# A wrapper on the `Str` or `gist` of a core type runs where the type's values
# are shown or joined, inside a list too.

plan 14;

{
    my $wrapped = Int.^find_method("Str").wrap(method { "<" ~ callsame() ~ ">" });
    my ($gist, $list, $nested, $joined, $str, $hash) =
        3.gist, (3, 4).gist, [3, [4]].gist, (3, 4).join("-"), (3, 4).Str, {a => 3}.gist;
    Int.^find_method("Str").unwrap($wrapped);
    is $gist, '<3>', 'Int: gist';
    is $list, '(<3> <4>)', 'Int: gist of a list';
    is $nested, '[<3> [<4>]]', 'Int: gist of a nested array';
    is $joined, '<3>-<4>', 'Int: join';
    is $str, '<3> <4>', 'Int: Str of a list';
    is $hash, '{a => <3>}', 'Int: gist of a hash';
    is (3, 4).join("-"), '3-4', 'the wrapper is gone after unwrap';
}

{
    my $wrapped = Rat.^find_method("Str").wrap(method { "rat" });
    my @got = 1.5.gist, (1.5, "x").join(" ");
    Rat.^find_method("Str").unwrap($wrapped);
    is @got[0], 'rat', 'Rat: gist';
    is @got[1], 'rat x', 'Rat: join';
}

{
    my $wrapped = Date.^find_method("Str").wrap(method { "day" });
    my $date = Date.new(2020, 1, 1);
    my @got = $date.gist, ($date, "x").join(" ");
    Date.^find_method("Str").unwrap($wrapped);
    is @got[0], 'day', 'Date: gist';
    is @got[1], 'day x', 'Date: join';
}

{
    class A { }
    my $wrapped = A.^find_method("Str").wrap(method { "object" });
    my $got = (A.new, 1).join("-");
    A.^find_method("Str").unwrap($wrapped);
    is $got, 'object-1', 'the inherited Str of a class: join, and Int keeps its own';
}

{
    my $wrapped = List.^find_method("gist").wrap(method { "<" ~ callsame() ~ ">" });
    my $got = (1, 2, (3, 4)).gist;
    List.^find_method("gist").unwrap($wrapped);
    is $got, '<(1 2 <(3 4)>)>', 'List.gist: callsame shows the inner lists through the wrapper';
}

{
    my $wrapped = List.^find_method("Str").wrap(method { "<" ~ callsame() ~ ">" });
    my $got = (1, (2, 3)).Str;
    List.^find_method("Str").unwrap($wrapped);
    is $got, '<1 <2 3>>', 'List.Str: the same';
}
