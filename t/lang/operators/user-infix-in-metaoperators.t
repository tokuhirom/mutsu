use Test;

# A user `infix:<op>` that replaces a built-in one runs under the
# metaoperators too (#23247). Measured on rakudo 2026.09.

plan 26;

{
    my sub infix:<*>($a, $b) { "($a.$b)" }
    is ([*] 1, 2, 3), '((1.2).3)', '[*]';
    is ([\*] 1, 2, 3).join(' '), '1 (1.2) ((1.2).3)', '[\*]';
    is (1 Z* 2)[0], '(1.2)', 'Z*';
    is ((1, 2) X* 3).join(' '), '(1.3) (2.3)', 'X*';
    is ((1, 2) »*» 3).join(' '), '(1.3) (2.3)', '»*»';
    dies-ok { [*] 5 }, 'one element calls the routine with one argument';
    dies-ok { [*] () }, 'no element calls it with none';
}
is ([*] 1, 2, 3), 6, 'the built-in outside the block';
is (2 Z* 3)[0], 6, 'Z* outside the block';

{
    my sub infix:<**>($a, $b) { "($a.$b)" }
    is ([**] 1, 2, 3), '(1.(2.3))', 'the operator keeps its associativity';
}
{
    my sub infix:<&&>($a, $b) { "($a.$b)" }
    is ([&&] 1, 2, 3), '((1.2).3)', '[&&]';
}
{
    my sub infix:<+>($a, $b) { &CORE::infix:<+>($a, $b) * 2 }
    is ([+] 1, 2, 3), 18, 'a body that calls the core operator';
    is (1 Z+ 2)[0], 6, 'and under Z';
}
{
    my sub infix:<->(*@a) { 's' ~ @a.elems }
    is ([-] 1, 2, 3), 's2', 'a slurpy routine is folded pairwise';
    is ([-] ()), 's0', 'and answers no element';
}
{
    class V { has $.v }
    multi infix:<+>(V $a, V $b) { V.new(v => $a.v + $b.v) }
    is ([+] V.new(v => 1), V.new(v => 2)).v, 3, 'a multi joins the built-in candidates';
    is ([+] 1, 2, 3), 6, 'which still answer the rest';
}
{
    my $handle = &infix:<%>.wrap(sub (|c) { 42 });
    is ([%] 7, 4), 42, 'a wrapped built-in';
    &infix:<%>.unwrap($handle);
    is ([%] 7, 4), 3, 'and unwrapped again';
}

# A metaoperator takes a user's short-circuiting infix as a routine.
{
    my sub infix:<and>($a, $b) { "($a.$b)" }
    is ([and] 1, 2, 3), '((1.2).3)', '[and]';
}
{
    my sub infix:<//>($a, $b) { "($a.$b)" }
    is-deeply ([\//] 1, 2, 3).List, (1, '(1.2)', '((1.2).3)'), '[\//]';
}
{
    my sub infix:<&&>($a, $b) { "($a.$b)" }
    is-deeply (1 X&& 2).List, ('(1.2)',), 'X&&';
    is-deeply (1 Z&& 2).List, ('(1.2)',), 'Z&&';
}
{
    multi sub infix:<&&>(Str $a, Str $b) { "($a.$b)" }
    is ([&&] 1, 2, 3), 3, 'a multi leaves other operands to the core operator';
    is ([&&] 'a', 'b'), '(a.b)', '... and takes its own';
}
is ([&&] 1, 2, 3), 3, 'outside those scopes the operator is the core one';
