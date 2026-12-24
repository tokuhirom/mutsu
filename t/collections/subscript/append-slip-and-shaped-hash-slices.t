use Test;

plan 18;

# A Slip held in a variable is one argument of append and prepend.
{
    my $s = slip(1, 2);
    my @a; @a.append($s);
    is @a.elems, 1, 'append of one held Slip adds one element';
    my @b = 0; @b.prepend($s);
    is @b.elems, 2, 'prepend likewise';
    my @c; @c.append(slip(1, 2));
    is-deeply @c, [1, 2], 'a Slip written in the call gives its elements';
    my @d; @d.append($s, 3);
    is-deeply @d, [1, 2, 3], 'a held Slip beside another argument gives its elements';
    my @e; @e.prepend($s, 3);
    is-deeply @e, [1, 2, 3], '... to prepend too';
    my @f; @f.push($s);
    is-deeply @f, [1, 2], 'push of a held Slip gives its elements';
}

is (quietly FatRat.Real).^name, 'FatRat', 'FatRat.Real is a FatRat';

# A slice of a shaped hash
{
    my %h{Str;Int};
    is-deeply (%h{"a", "b";1} = 5, 6), (5, 6), 'a slice assignment gives what it stored';
    is-deeply (%h{"a";1}, %h{"b";1}), (5, 6), 'each key list has its value';
    %h{"a";2, 3} = 7, 8;
    is-deeply %h.keys.map(*.List).sort.List, (("a", 1), ("a", 2), ("a", 3), ("b", 1)),
        'the keys are key lists';
    is-deeply %h{"a", "b";1, 2}, (5, 7, 6, Any), 'a slice reads each key list';
    is-deeply %h{"a";*}.sort.List, (5, 7, 8), 'a * names the keys there are';
    is-deeply %h{*;1}.sort.List, (5, 6), '... in any dimension';
    is-deeply %h{*;*}.sort.List, (5, 6, 7, 8), '... and in all';
    %h{"c", "d";1} = 9;
    is-deeply (%h{"c";1}, %h{"d";1}:exists, %h{"d";1}), (9, True, Any), 'a missing value is Any';
    throws-like { %h{*;1} = 1, 2 }, Exception, message => /'Cannot assign to *'/, 'no * dimension';
    dies-ok { %h{"a", "b";"x"} = 1, 2 }, 'a key of another type is refused';
    my Int %t{Str;Int};
    throws-like { %t{"a", "b";1} = 1, "x" }, X::TypeCheck::Assignment, 'and so is a value';
}
