use Test;

# Constructs rakudo 2026.11 parses that mutsu rejected, found by running
# mutsu-syntax over 39 Raku projects (#22656). Each expectation is rakudo's.

plan 37;

# 1. A listop's trailing comma before `]`.
{
    my @in = 1, 2;
    is-deeply [shift @in,], [1], 'listop with a trailing comma inside [ ]';
}

# 2. A loose `not` as the operand of a tighter infix.
{
    sub b($) { False }
    is-deeply (" not" xx not b(1)), (" not",), '`xx not ...`';
    is 3 + not 0 + 1, 3, '`not` keeps its loose operand after `+`';
}

# 3. The sequence operator as a reduction.
{
    sub f($len, @i = [...] (0, 1).Slip xx 2) { @i }
    is-deeply f(1).List, (0, 1, 0, 1), '[...] as a parameter default';
    is-deeply ([...] 1, 3, 9).List, (1 .. 9).List, '[...] over waypoints';
    is-deeply ([...] 1), (1,), '[...] of one waypoint is a one-element list';
    is-deeply ([\...] 1, 3).map(*.List), ((1,), (1, 2, 3)).Seq, '[\\...] makes one sequence per prefix';
    throws-like { [...^] 1 }, Exception, message => /'Too few positionals'/,
        '[...^] needs two waypoints';
}

# 4. A statement prefix with a modifier as a `given` topic.
{
    my @r = 1, 2;
    my $seen;
    given flat gather take 1 for @r { $seen = $_ }
    is-deeply $seen.List, (1, 1), '`gather take 1 for @r` before a block';
}

# 7. A named anonymous enum.
is-deeply (anon enum RGB <R G B>), Map.new((R => 0, G => 1, B => 2)), 'anon enum NAME <...>';

# 8, 21. Bracketed assignment operators.
{
    my $x = True;
    $x [&&]= 5;
    is $x, 5, '[&&]=';
    my @a = 1, 2;
    @a[0] [=] 8;
    is-deeply @a, [8, 2], '[=]';
    my $y = 1;
    $y [&&=] 7;
    is $y, 7, '[&&=]';
}

# 9. A capture parameter on a `for` pointy block.
{
    my @s = 1, 2;
    my @got;
    for @s<> -> $x, |c { @got.push: $x }
    is-deeply @got, [1, 2], 'for ... -> $x, |c';
}

# 11, 17, 19. The S (sequential) metaoperator.
{
    my $i = 4;
    is $i S%% 2, True, 'S%%';
    is 4 S+ 2, 6, 'S+';
    is-deeply (1 S.. *)(3), 1 .. 3, 'S.. primes a bare *';
    is (Any Sorelse *.succ)(41), 42, 'Sorelse primes like an ordinary infix';
}

# 12. A hyper zen angle slice.
throws-like { ({:a(1)}, {:a(2)})>><> }, Exception,
    message => /'nodemap only supports Callables with a single parameter, got 3'/,
    '>><> hands &postcircumfix:<{ }> to nodemap, which refuses it';
throws-like { ({:a(1)},)»{} }, Exception, message => /'got 3'/, '»{} likewise';
is-deeply (1, 2)»[], (1, 2), '»[] is still a no-op';

# 13. A loop control whose value is a call.
throws-like { for ^3 { next slip(7, 8) if $_ == 1 } }, Exception,
    message => /'next(Slip:D)'/, 'next slip(...) reaches next at run time';

# 14. A typed array sub-signature (rakudo drops the type).
{
    sub f(Int [$a, $b]) { "$a $b" }
    is f([1, 2]), '1 2', 'Int [$a, $b]';
}

# 15. Type captures in a declaration list.
{
    my (::NT, (::NU, $ny)) := (Int, (Str, "x"));
    is NT.^name, 'Int', 'my (::T, ...) binds the type';
    is NU.^name, 'Str', 'a nested ::T';
    is $ny, 'x', 'beside a nested variable';
}

# 18. A negated base under X / Z / R.
{
    is-deeply (5 X!~~ *.succ)(41).List, (True,), 'X!~~';
    is-deeply ((5, 6) Z!~~ (5, 7)).List, (False, True), 'Z!~~';
    is-deeply (5 X!== 6).List, (True,), 'X!==';
}

# 20. `.=method` followed by a word-logical infix.
{
    my Int $x;
    given $x { .=new andthen .=new orelse .=new }
    is $x, 0, '.=new andthen .=new orelse .=new';
}

# 22. Keyword-named colonpairs.
{
    my class C { has $.for }
    is C.new(:for).for, True, ':for';
    is-deeply (:if), (if => True), ':if';
}

# 23. `.&?ROUTINE` on the topic.
{
    sub f($_) { .&?ROUTINE if $_ > 1; $_ }
    is f(1), 1, '.&?ROUTINE';
}

# 24. A pointy `when` block is called without arguments.
throws-like { given 1 { when Int -> $v { $v } } }, X::AdHoc,
    'when Int -> $v { } binds no argument';

# 26. Brackets in a word-list alternation are literal.
ok so "(" ~~ /< ( >/, '/< ( >/';

# 27. `get` takes a block as a listop argument.
lives-ok { EVAL q|sub g(&c) { }; my &get = &g; get -> 'x' { 1 }| }, 'get -> ... { }';

# 10. `my %h{T} .= new(...)` makes a keyed hash.
{
    my %h{Int} .= new(1 => 2);
    is-deeply %h.keyof, Int, 'my %h{T} .= new keeps the key type';
}
