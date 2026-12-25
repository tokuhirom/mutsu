use v6;
use Test;

# `:temp` and `:let` in a rule are `temp` and `let` statements whose scope is
# the rule, however the rule is called.

plan 50;

{
    my $a = 1;
    my regex r { :temp $a = 5; x $a }
    ok "x5" ~~ / <r> /, ':temp is seen in the rule';
    is $a, 1, '... and undone after it';
    ok "ax5" ~~ / a <r> /, 'after another atom';
    is $a, 1, '... and undone';
    is ("x51" ~~ / <r> $a /).Str, 'x51', 'undone when the rule returns, not at the end of the match';
    nok "x7" ~~ / <r> /, 'a rule that does not match';
    is $a, 1, '... and undone';
    is "ax5b".subst(/<r>/, '-'), 'a-b', 'in a substitution';
    my $r = regex { :temp $a = 6; x $a };
    ok "x6" ~~ / <$r> /, 'in a regex value';
    is $a, 1, '... and undone';
}
{
    my $a = 1;
    my regex r { :let $a = 5; x $a }
    ok "x5" ~~ / <r> /, ':let is seen in the rule';
    is $a, 5, '... and kept when it matches';
    $a = 1;
    is ("x55" ~~ / <r> $a /).Str, 'x55', 'kept for the rest of the match';
    $a = 1;
    ok "x5" ~~ / <&r> /, 'a rule that captures nothing';
    is $a, 5, '... keeps it too';
    $a = 1;
    nok "x5y" ~~ / <r> z /, 'the rule matches, the pattern around it does not';
    is $a, 5, '... and it is kept';
}
{
    my $a = 1;
    my regex r { :let $a = 5; x $a? }
    nok "xy5" ~~ / <r> z /, 'the same for a rule that can be entered again';
    is $a, 5, '... which has matched once';
}
{
    my $a = 1;
    my @seen;
    my regex r { :temp $a = 5; x+ { @seen.push: $a } }
    is ("xxxy" ~~ / <r> { @seen.push: $a } xx /).Str, 'xxx', 'backtracking into the rule';
    is-deeply @seen, [5, 1, 1, 1, 1, 1], '... does not run the statement again';
    is $a, 1, '... and undoes it at the end';
}
{
    my $a = 1;
    my regex r { x :temp $a = 5; $a }
    ok "x5" ~~ / <r> /, ':temp in the middle of a rule';
    is $a, 1, '... is undone';
    my regex s { x :let $a = 5; $a }
    ok "x5" ~~ / <s> /, ':let in the middle of a rule';
    is $a, 5, '... is kept';
}
{
    my $a = 1;
    my @seen;
    my regex r { :temp $a = $a + 1; x { @seen.push: $a } <r>? }
    ok "xxx" ~~ / <r> /, 'a rule that calls itself';
    is-deeply @seen, [2, 3, 4], '... starts from the caller\'s value';
    is $a, 1, '... and each call undoes its own';
}
{
    my $a = 1;
    my @seen;
    my regex r { :temp $a = 5; x || y { @seen.push: $a } }
    ok "y" ~~ / <r> /, 'the second branch of a rule';
    is-deeply (@seen, $a), ([5], 1), '... still sees the :temp of the first';
    my regex s { :temp $a = 7; [ xy || x ] <?{ @seen.push: $a; $/ eq 'x' }> }
    ok "xy" ~~ / <s> /, 'backtracking inside the rule';
    is-deeply (@seen, $a), ([5, 7, 7], 1), '... keeps it';
}
{
    my @a = 1, 2;
    my %h = a => 1;
    my $seen;
    my regex r { :temp @a = 5, 6; :temp %h<a> = 3; x { $seen = "@a[] %h<a>" } }
    ok "x" ~~ / <r> /, 'an array and an element of a hash';
    is $seen, '5 6 3', '... are seen in the rule';
    is-deeply (@a, %h), ([1, 2], {a => 1}), '... and undone';
    my regex l { :let @a = 5, 6; x }
    ok "x" ~~ / <l> /, ':let of an array';
    is-deeply @a, [5, 6], '... is kept';
}
{
    my $a = 1;
    my $seen;
    my regex r { :temp $a; { $a = 9 } x { $seen = $a } }
    ok "x" ~~ / <r> /, ':temp without a value';
    is-deeply ($seen, $a), (9, 1), '... undoes what a block assigned';
    my regex p($n) { :temp $a = $n; x { $seen = $a } }
    ok "x" ~~ / <p(8)> /, 'a value from a parameter';
    is-deeply ($seen, $a), (8, 1), '... is undone';
}
{
    my $a = 1;
    my @seen;
    my grammar G {
        token TOP { <r> <s> }
        token r   { :temp $a = 5; <t> }
        token s   { y { @seen.push: $a } }
        token t   { x { @seen.push: $a } }
    }
    ok G.parse("xy"), 'in a grammar';
    is-deeply @seen, [5, 1], '... for the rules it calls, not the ones after it';
    is $a, 1, '... and undone';
    my grammar H {
        token TOP { :let $a = 5; <s> }
        token s   { y { @seen.push: $a } }
    }
    ok H.parse("y"), ':let in the start rule';
    is-deeply (@seen.tail, $a), (5, 5), '... is seen below it and kept';
}
{
    sub f($n) {
        my $a = $n;
        my regex r { :temp $a = 5; x $a }
        ("x5" ~~ / <r> /).so, $a
    }
    is-deeply f(1), (True, 1), 'a variable of a routine';
    is-deeply f(2), (True, 2), '... on every call';
    my $a = 1;
    my regex d { :temp $a = 5; x { die "oops" } }
    try "x" ~~ / <d> /;
    is $a, 1, 'undone when the rule dies';
}
