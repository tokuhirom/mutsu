use Test;

# A `once` (and a `state`) in a nested block belongs to that block: it runs
# again each time the enclosing block is entered anew, and once over the
# iterations of a loop. Each routine below is called twice.

plan 49;

{
    sub f { my $r = 0; (once $r++) for ^3; $r }
    is (f, f).join(','), '1,0',
        '(once $r++) for ^3';
}
{
    sub f { (state $x = 10)++ for ^3; $x }
    is (f, f).join(','), '13,16',
        '(state $x = 10)++ for ^3; $x';
}
{
    sub f { my $r = 0; my $i = 0; (once $r++) while $i++ < 3; $r }
    is (f, f).join(','), '1,0',
        'my $i = 0; (once $r++) while $i++ < 3';
}
{
    sub f { my $r = 0; (once $r++) if 1; $r }
    is (f, f).join(','), '1,0',
        '(once $r++) if 1';
}
{
    sub f { my $r = 0; { once $r++ } for ^3; $r }
    is (f, f).join(','), '1,1',
        '{ once $r++ } for ^3';
}
{
    sub f { my $r = 0; given 1 { once $r++ }; $r }
    is (f, f).join(','), '1,1',
        'given 1 { once $r++ }';
}
{
    sub f { my $r = 0; given 1 { when 1 { once $r++ } }; $r }
    is (f, f).join(','), '1,1',
        'given 1 { when 1 { once $r++ } }';
}
{
    sub f { my $r = 0; do { once $r++ }; $r }
    is (f, f).join(','), '1,1',
        'do { once $r++ }';
}
{
    sub f { my $r = 0; try { once $r++ }; $r }
    is (f, f).join(','), '1,1',
        'try { once $r++ }';
}
{
    sub f { my $r = 0; with 1 { once $r++ }; $r }
    is (f, f).join(','), '1,1',
        'with 1 { once $r++ }';
}
{
    sub f { my $r = 0; my $i = 0; repeat { once $r++ } while $i++ < 3; $r }
    is (f, f).join(','), '1,1',
        'my $i = 0; repeat { once $r++ } while $i++ < 3';
}
{
    sub f { my $r = 0; unless 0 { once $r++ }; $r }
    is (f, f).join(','), '1,1',
        'unless 0 { once $r++ }';
}
{
    sub f { my $r = 0; if 0 {} else { once $r++ }; $r }
    is (f, f).join(','), '1,1',
        'if 0 {} else { once $r++ }';
}
{
    sub f { my $r = 0; if 0 {} elsif 1 { once $r++ }; $r }
    is (f, f).join(','), '1,1',
        'if 0 {} elsif 1 { once $r++ }';
}
{
    sub f { my $r = 0; for ^3 { if 1 { once $r++ } }; $r }
    is (f, f).join(','), '3,3',
        'for ^3 { if 1 { once $r++ } }';
}
{
    sub f { my $r = 0; for ^3 { for ^2 { once $r++ } }; $r }
    is (f, f).join(','), '3,3',
        'for ^3 { for ^2 { once $r++ } }';
}
{
    sub f { my $r = 0; for ^3 { my $c = { once $r++ }; $c(); $c() }; $r }
    is (f, f).join(','), '3,3',
        'for ^3 { my $c = { once $r++ }; $c(); $c() }';
}
{
    sub f { my $r = 0; my @x = do for ^3 { once $r++ }; $r }
    is (f, f).join(','), '1,1',
        'my @x = do for ^3 { once $r++ }';
}
{
    sub f { my $r = 0; my @x = gather for ^3 { take (once $r++) }; $r }
    is (f, f).join(','), '1,1',
        'my @x = gather for ^3 { take (once $r++) }';
}
{
    sub f { my $r = 0; for ^3 { FIRST $r++ }; $r }
    is (f, f).join(','), '1,1',
        'for ^3 { FIRST $r++ }';
}
{
    sub f { my $r = 0; for ^3 { try { once { $r++; die "x" } } }; $r }
    is (f, f).join(','), '3,3',
        'for ^3 { try { once { $r++; die "x" } } }';
}
{
    sub f { my $r = 0; for ^3 { my $y = once { last }; $r++ }; $r }
    is (f, f).join(','), '0,0',
        'for ^3 { my $y = once { last }; $r++ }';
}
{
    sub f { my $r = 0; $r += once { 5 } for ^3; $r }
    is (f, f).join(','), '15,15',
        '$r += once { 5 } for ^3';
}
{
    sub f { my $r = 0; react { whenever Supply.from-list(1,2,3) { once $r++ } }; $r }
    is (f, f).join(','), '1,1',
        'react { whenever Supply.from-list(1,2,3) { once $r++ } }';
}
{
    sub f { my $r = 0; await start { for ^3 { once $r++ } }; $r }
    is (f, f).join(','), '1,1',
        'await start { for ^3 { once $r++ } }';
}
{
    sub f { my $r = 0; (1..3).map({ if 1 { once $r++ } }).eager; $r }
    is (f, f).join(','), '3,3',
        '(1..3).map({ if 1 { once $r++ } }).eager';
}
{
    sub f { my $r = 0; (1..3).grep({ once $r++; 1 }).eager; (1..3).first({ once $r++; 0 }); $r }
    is (f, f).join(','), '2,2',
        '(1..3).grep({ once $r++; 1 }).eager; (1..3).first({ once $r++; 0 })';
}
{
    sub f { my @a = 1..3; my $r = 0; @a.sort({ once $r++; $_ }).eager; $r }
    is (f, f).join(','), '1,1',
        'my @a = 1..3; @a.sort({ once $r++; $_ }).eager';
}
{
    sub f { my $r = 0; try { state $x = $r++; }; $r }
    is (f, f).join(','), '1,1',
        'try { state $x = $r++; }';
}
{
    sub f { my $r = 0; for ^3 { state $k = 0; $k++; $r = $k; CATCH { } }; $r }
    is (f, f).join(','), '3,3',
        'for ^3 { state $k = 0; $k++; $r = $k; CATCH { } }';
}
{
    sub f { my $r = 0; for ^2 { try { once $r++; } }; $r }
    is (f, f).join(','), '2,2',
        'for ^2 { try { once $r++; } }';
}
{
    sub f { my $r = 0; for ^2 { once $r++; CATCH { default { } } }; $r }
    is (f, f).join(','), '1,1',
        'for ^2 { once $r++; CATCH { default { } } }';
}
{
    sub f { my $r = 0; once $r++; CATCH { default { } }; $r }
    is (f, f).join(','), '1,0',
        'once $r++; CATCH { default { } }';
}
{
    sub f { my $r = 0; try once $r++; $r }
    is (f, f).join(','), '1,0',
        'try once $r++';
}
{
    sub f { my $r = 0; my $x = try { once $r++; 5 }; $r }
    is (f, f).join(','), '1,1',
        'my $x = try { once $r++; 5 }';
}
{
    sub f { my $r = 0; try { once $r++; } for ^3; $r }
    is (f, f).join(','), '3,3',
        'try { once $r++; } for ^3';
}
{
    sub f { my $r = 0; try { state $x = 0; $x++; $r = $x } for ^3; $r }
    is (f, f).join(','), '1,1',
        'try { state $x = 0; $x++; $r = $x } for ^3';
}
{
    sub f { my $r = 0; try { once $r++; CATCH { default { } } } for ^3; $r }
    is (f, f).join(','), '3,3',
        'try { once $r++; CATCH { default { } } } for ^3';
}
{
    sub f { my $r = 0; (try { once $r++ }) for ^3; $r }
    is (f, f).join(','), '3,3',
        '(try { once $r++ }) for ^3';
}
{
    sub f { my $r = 0; for ^3 { { once $r++; CATCH { default { } } } }; $r }
    is (f, f).join(','), '3,3',
        'for ^3 { { once $r++; CATCH { default { } } } }';
}
{
    sub f { my $r = 0; { once $r++; CATCH { default { } } } for ^3; $r }
    is (f, f).join(','), '1,1',
        '{ once $r++; CATCH { default { } } } for ^3';
}
{
    sub g(&c) { c() for ^3 };
    sub f { my $r = 0; g({ once $r++ }); $r }
    is (f, f).join(','), '1,1',
        'g({ once $r++ })';
}
{
    sub g(&c) { c() for ^3 };
    sub f { my $r = 0; g(-> { once $r++ }); $r }
    is (f, f).join(','), '1,1',
        'g(-> { once $r++ })';
}
{
    sub g(&c) { c() for ^3 };
    sub f { my $r = 0; g(sub { once $r++ }); $r }
    is (f, f).join(','), '1,1',
        'g(sub { once $r++ })';
}
{
    sub f { my $r = 0; (^3).reduce({ once $r++; $^a + $^b }); $r }
    is (f, f).join(','), '1,1',
        '(^3).reduce({ once $r++; $^a + $^b })';
}
{
    sub f { my $r = 0; ^3 .map: { once $r++ }; $r }
    is (f, f).join(','), '1,1',
        '^3 .map: { once $r++ }';
}
{
    sub f { my $r = 0; my @a = (^3).map: { (^2).map({ once $r++ }).eager }; $r }
    is (f, f).join(','), '3,3',
        'my @a = (^3).map: { (^2).map({ once $r++ }).eager }';
}
{
    sub f { my $r = 0; "abc".subst(/./, { once $r++; "x" }, :g); $r }
    is (f, f).join(','), '1,1',
        '"abc".subst(/./, { once $r++; "x" }, :g)';
}
{
    sub f { my $r = 0; my &m = my sub { once $r++ }; m() for ^3; $r }
    is (f, f).join(','), '1,1',
        'my &m = my sub { once $r++ }; m() for ^3';
}
