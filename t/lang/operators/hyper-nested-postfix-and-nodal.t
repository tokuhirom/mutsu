use Test;

# Hyper postfix operators and nodal subs on nested lists, elements of a range
# of Nums, and the leftovers of the same law files (#23670).

plan 35;

# --- postfix operators go down to the numbers
is-deeply (1, (2, 3))»i, (1i, $(2i, 3i)), '»i on a nested list';
is-deeply [[2, 3], [4, [5]]]»i, [[2i, 3i], [4i, [5i]]], '... and on nested arrays';
{
    sub postfix:<!!>($x) { $x * 10 }
    is-deeply (1, (2, 3))»!!, (10, $(20, 30)), 'a postfix of the user';
    is-deeply [[1, 2], [3]]»!!, [[10, 20], [30]], '... on arrays';
    is-deeply { a => 1, b => [2, 3] }»!!, { a => 10, b => $[20, 30] }, '... on a hash';
}
{
    my $n = [[2, 3], [4, [5, 6]]];
    $n»++;
    is-deeply $n, $[[3, 4], [5, [6, 7]]], '»++ steps the numbers';
}

# --- a nodal sub takes each element whole
{
    my $runs = 0;
    sub size($x) is nodal { $runs++; $x.elems }
    my $l = ((1, 2), (3, 4, 5));
    is-deeply $l».&size, (2, 3), '».& of a nodal sub';
    is-deeply $l».?&size, (2, 3), '».?&';
    is-deeply $l».+&size, ((2,), (3,)), '».+&';
    is-deeply $l».*&size, ((2,), (3,)), '».*&';
    is $runs, 8, 'one call for each element';
    my &anon = sub ($x) is nodal { $x.elems };
    is-deeply $l».&anon, (2, 3), 'a nodal anonymous sub';
    is-deeply [[1, 2], [3]]».&size, (2, 1), 'over an array it is a List';
    sub twice($x) { $x * 2 }
    is-deeply $l».&twice, ($(2, 4), $(6, 8, 10)), 'another sub takes the numbers';
    is-deeply $l».&elems, (2, 3), 'the core elems is nodal';
}

# --- elements of a range have the type of its start
is-deeply (1e0 .. 3e0)[0], 1e0, 'a range of Nums';
is-deeply (1e0 .. 3e0)[* - 1], 3e0, '... from its end';
is-deeply (0e0 .. 3e0)[1, 2], (1e0, 2e0), '... a list of positions';
is-deeply (0e0 .. 3e0)[1 .. 2], (1e0, 2e0), '... a range of positions';
is-deeply (0e0 .. 3e0)[^2], (0e0, 1e0), '... an open one';
is-deeply (1e0 ^.. 3e0)[0], 2e0, '... without its start';
is-deeply (1.0 .. 3)[1], 2.0, 'a range of Rats';
is-deeply (1 .. 3e0)[1], 2, 'a range from an Int to a Num';
is-deeply (1e0 .. 3e0)[5], Nil, 'past the end';

# --- hidden parents
{
    my role R0 { }
    my class C0 does R0 { }
    my class C1 hides C0 does R0 { }
    is-deeply C1.^mro_unhidden(:roles).map(*.^name).List, <C1 R0 Any Mu>.map(*.Str).List, 'a class keeps its own role';
    is-deeply C1.^mro(:roles).map(*.^name).List, <C1 R0 C0 R0 Any Mu>.map(*.Str).List, '.^mro has them all';
    my class C2 hides C0 { }
    is-deeply C2.^mro_unhidden(:roles).map(*.^name).List, <C2 Any Mu>.map(*.Str).List, 'the role of a hidden parent is left out';
}

# --- an unknown trait on a variable
for 'my $a is readonly = 5', 'my @a is readonly', 'my $a is nosuch' -> $code {
    my $trait = $code.words[3];
    throws-like $code, X::Comp::Trait::Unknown, type => 'is', subtype => $trait,
        message => /"unknown trait 'is' -> '$trait'"/, $code;
}
throws-like { EVAL 'my $a is nosuch' }, X::Comp::Trait::Unknown, declaring => ' variable', 'what was declared';
throws-like { EVAL 'my %h is readonly = a => 1' }, X::Comp::Trait::Unknown, 'a hash';

# After a step the inner lists stand in containers; an operator still goes down.
{
    my $a = [[2, 3], [4, [5, 6]]];
    $a»++;
    sub postfix:<zz>($x) { $x * 2 }
    is-deeply $a»zz, [[6, 8], [10, [12, 14]]], 'a user postfix after a »++';
    is-deeply $a»i, [[3i, 4i], [5i, [6i, 7i]]], '»i after a »++';
    my %h = a => [1, [2, 3]];
    %h»++;
    is-deeply %h»zz, {a => [4, [6, 8]]}, 'in a hash';
}
