use Test;

# The code and the interpolations of a rule read the variables of the body that
# declares the rule, whichever grammar runs it.

plan 24;

# Two composed roles with a variable of one name.
{
    role A { my $v = 1; token t { a <?{ $v == 1 }> } }
    role B { my $v = 2; token u { b <?{ $v == 2 }> } }
    grammar G does A does B { token TOP { <t> <u> } }
    ok G.parse('ab'), "a rule's assertion reads its own role's variable";
}
{
    my @seen;
    role C { my $v = 0; token t { a { $v++ } }; method n { $v } }
    role D { my $v = 10; token u { b { $v++ } }; method m { $v } }
    grammar H does C does D { token TOP { [<t> <u>]+ } }
    H.parse('abab');
    is (H.n, H.m), (2, 12), "a rule's block writes its own role's variable";
}
{
    role E { my $v = 'a'; token t { $v } }
    grammar I does E { my $v = 'b'; token u { $v }; token TOP { <t> <u> } }
    ok I.parse('ab'), "an interpolated scalar is the one of the rule's body";
}
{
    role F { my @v = <a c>; token t { @v } }
    role J { my @v = <b d>; token u { @v } }
    grammar K does F does J { token TOP { [<t> <u>]+ } }
    ok K.parse('abcd'), "so is an interpolated array";
}
{
    my @seen;
    role L { sub f { 1 }; token t { a { @seen.push(f()) } } }
    grammar M does L { sub f { 2 }; token u { b { @seen.push(f()) } }; token TOP { <t> <u> } }
    M.parse('ab');
    is @seen, (1, 2), "a rule calls the routine of its own body";
}
{
    my @seen;
    role N { my $v = 1; proto token t {*}; token t:sym<a> { a { @seen.push($v) } } }
    role O { my $v = 2; token u($x) { b { @seen.push($v, $x) } } }
    grammar P does N does O { token TOP { <t> <u(7)> } }
    P.parse('ab');
    is @seen, (1, 2, 7), 'a proto candidate, and a rule with a parameter';
}
{
    my @seen;
    role Q { my $v = 1; token t { a { @seen.push($v) } } }
    role R { my $v = 2; }
    grammar S does Q does R { }
    S.subparse('a', :rule<t>);
    is @seen, (1,), 'a role rule as the start rule';
}

# An inherited rule.
{
    my @seen;
    grammar T { my $v = 1; token t { a { @seen.push($v) } }; token u { b }; token TOP { <t> <u> { @seen.push($v) } } }
    grammar U is T { my $v = 2; token u { b { @seen.push($v) } } }
    U.parse('ab');
    is @seen, (1, 2, 1), 'an inherited rule reads the variable of its own grammar';
    @seen = ();
    T.parse('ab');
    is @seen, (1, 1), '... and the parent is not disturbed';
}
{
    grammar V { my $v = 'a'; token t { $v }; token c { <{ $v }> }; token d { $($v) }; token TOP { <t> <c> <d> } }
    grammar W is V { my $v = 'b' }
    ok W.parse('aaa'), 'interpolations of an inherited rule';
    nok W.parse('bbb'), '... are not those of the heir';
}
{
    my @seen;
    grammar X { sub f { 1 }; token t { a { @seen.push(f()) } }; token u { b }; token TOP { <t> <u> } }
    grammar Y is X { sub f { 2 }; token u { b { @seen.push(f()) } } }
    Y.parse('ab');
    is @seen, (1, 2), 'an inherited rule calls the routine of its own grammar';
}
{
    my $w;
    grammar Z { my $v = 1; token t { :my $x = $v; a { $w = $x } }; token TOP { <t> } }
    grammar ZZ is Z { my $v = 2 }
    ZZ.parse('a');
    is $w, 1, "a :my initializer reads the rule's own grammar";
}

# What the rule binds itself is nearer than the body.
{
    my @seen;
    grammar AA { my $v = 1; token t($v) { a <?{ $v == 5 }> { @seen.push($v) } }; token TOP { <t(5)> { @seen.push($v) } } }
    ok AA.parse('a'), 'a parameter shadows the variable in an assertion';
    is @seen, (5, 1), '... and in a block, for that rule only';
}
{
    my @seen;
    grammar AB { my $v = 1; token t { :my $v = 9; a { $v++ } b { @seen.push($v) } }; token TOP { <t> { @seen.push($v) } } }
    AB.parse('ab');
    is @seen, (10, 1), "so does a :my variable, also when it is written";
}
{
    my $seen;
    grammar AC { my $v = 1; token TOP($v) { a { $seen = $v } } }
    AC.parse('a', :args(\(5)));
    is $seen, 5, 'and a parameter of the start rule';
}
{
    grammar AD { my $v = 'x'; token t($v) { $v }; token TOP { <t('a')> } }
    grammar AE is AD { my $v = 'b' }
    ok AD.parse('a'), 'an interpolated parameter';
    ok AE.parse('a'), '... of an inherited rule';
}

# The keys of `my enum`s.
{
    role BA { my enum EA <x y>; method a { x.value } }
    role BB { my enum EB <y x>; method b { x.value } }
    class BC does BA does BB { }
    is (BC.a, BC.b), (0, 1), "each role keeps the keys of its enum";
}
{
    role BD { my enum EC <x y>; method a { x.value } }
    class BE does BD { my enum ED (x => 5); method b { x.value } }
    is (BE.a, BE.b), (0, 5), 'and so does the class';
}
{
    role BF { my enum EE <x y>; sub f { y }; method a { f().value } }
    role BG { my enum EF (y => 5); sub g { y }; method b { g().value } }
    class BH does BF does BG { }
    is (BH.a, BH.b), (1, 5), "a role's sub reads its role's keys";
}
{
    role BI { my enum EG <x y>; method a($p = x) { $p.value } }
    role BJ { my enum EH <y x>; method b($p = x) { $p.value } }
    class BK does BI does BJ { }
    is (BK.a, BK.b), (0, 1), 'so does a parameter default';
}
{
    role BL { my enum EI <x y>; method a { x.value } }
    class BM does BL { }
    is BM.a, 0, 'a class with one enum of the name';
}
