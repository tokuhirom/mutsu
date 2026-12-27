use Test;

# `my &name = …` declares the name before its initializer runs (#24929): a
# closure in it calls the variable, also when a core routine has the name, and
# whichever way the variable is declared.

plan 26;

{
    my &grep = sub ($n, $t) { $n < 3 ?? grep($n + 1, $t) !! 'own' };
    is grep(1, 2), 'own', 'my &grep';
}
{
    my &abs = sub ($n) { $n ?? &abs($n - 1) !! 'own' };
    is abs(3), 'own', 'my &abs, called as &abs(…)';
}
{
    my &uc := -> $s { $s.chars > 3 ?? 'own' !! uc($s ~ 'x') };
    is uc('a'), 'own', 'bound';
}
{
    my &push = sub ($n) { $n < 3 ?? push($n + 1) !! 'own' };
    is push(1), 'own', 'my &push';
}
{
    my &map = -> $n, $t { my &inner = { map($n + 1, $t) }; $n < 3 ?? inner() !! 'own' };
    is map(1, 2), 'own', 'from a closure in the closure';
}
{
    our &sort = sub ($n, $t) { $n < 3 ?? sort($n + 1, $t) !! 'own' };
    is sort(1, 2), 'own', 'our';
}
{
    constant &fc = sub ($n) { $n < 3 ?? fc($n + 1) !! 'own' };
    is fc(1), 'own', 'constant';
}
{
    my (&max, $z) = sub ($n) { $n < 3 ?? max($n + 1) !! 'own' }, 4;
    is max(1), 'own', 'in a list';
    is $z, 4, '... beside a scalar';
}
{
    sub mk { my (&g, $z) = sub ($n) { $n ?? g($n - 1) !! 'own' }, 4; &g }
    is mk()(3), 'own', 'in a list, called after its scope is left';
}
if (my &abs = sub ($n) { $n ?? abs($n - 1) !! 'own' }) {
    is abs(3), 'own', 'in a condition';
}
{
    sub f { state &grep = sub ($n, $t) { $n < 3 ?? grep($n + 1, $t) !! 'own' }; grep(1, 2) }
    is (f, f).join(' '), 'own own', 'state &grep';
    sub g { state $g = sub ($n) { $n ?? $g($n - 1) !! 'own' }; $g(3) }
    is (g, g).join(' '), 'own own', 'state $g';
    my $runs = 0;
    sub h { state $h = do { $runs++; sub { $h.defined } }; $h() }
    is (h, h, h).join(' '), 'True True True', 'a state variable its closure reads';
    is $runs, 1, '... is initialized once';
}
{
    sub f(&abs = sub ($n) { $n ?? abs($n - 1) !! 'own' }) { abs(3) }
    is f(), 'own', 'the default of a & parameter';
    is f({ 'given' }), 'given', '... is not used for an argument';
    sub g($g = sub ($n) { $n ?? $g($n - 1) !! 'own' }) { $g(3) }
    is g(), 'own', 'the default of a scalar parameter';
    my $x = 5;
    sub h(Int $x = $x) { $x }
    is-deeply h(), Int, 'a default that reads its own parameter reads its type object';
    my $d = 'outer';
    sub k($d, :d(:$dir) = $d) { $dir }
    is k(5), 5, 'the key of a named parameter is no variable';
}

throws-like 'my &foo = &foo; 1', X::Syntax::Variable::Initializer, name => '&foo';
throws-like 'my &foo = { 1 }; { my &foo = &foo.assuming(1) }', X::Syntax::Variable::Initializer;

# A `use` in a block binds the routine nearer than a variable around the block.
sub output($code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close).lines.join('|')
}
is output('my &plan = { 3 }; { use Test; plan 1; ok 1 }; say plan()'),
    '1..1|ok 1 - |3', 'a block';
is output('my &plan = { 3 }; if 1 { use Test; plan 1; ok 1 }; say plan()'),
    '1..1|ok 1 - |3', 'an if';
is output('my &plan = { 3 }; sub f { use Test; my &p = &plan; p(1); ok 1 }; f(); say plan()'),
    '1..1|ok 1 - |3', 'a routine, through &plan';
is output('my &plan = { 3 }; { use Test; { my &plan = { 4 }; say plan() } }; say plan()'),
    '4|3', 'a variable in a block inside';
