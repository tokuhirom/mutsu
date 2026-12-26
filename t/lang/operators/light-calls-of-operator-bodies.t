use Test;

# Blocks whose body is one of the built-in operators, or a branch that ends in
# a variable, run as light calls: the answers and the containers stay the same.

plan 46;

my $k = 2;
my @l = 1, 2, 3;

is-deeply [1, 2, 3, 4].map(-> $a { $a %% $k }).List, (False, True, False, True), '%%';
is-deeply [1, 2, 3, 4].map(-> $a { $a !%% $k }).List, (True, False, True, False), '!%%';
is-deeply [4, 7].map(-> $a { $a gcd $k }).List, (2, 1), 'gcd';
is-deeply [4, 7].map(-> $a { $a lcm $k }).List, (4, 14), 'lcm';
is-deeply [1, 2].map(-> $a { $a eqv $k }).List, (False, True), 'eqv';
is-deeply [1, 2].map(-> $a { 'ab' x $a }).List, ('ab', 'abab'), 'x';
is-deeply [1, 2].map(-> $a { ($a xx $k).List }).List, ((1, 1), (2, 2)), 'xx';
is-deeply [1, 3].map(-> $a { $a before $k }).List, (True, False), 'before';
is-deeply [1, 3].map(-> $a { $a after $k }).List, (False, True), 'after';
is-deeply [1, 2].map(-> $a { $a ..^ 5 }).List, (1 ..^ 5, 2 ..^ 5), '..^';
is-deeply [1, 2].map(-> $a { 0 ^.. $a }).List, (0 ^.. 1, 0 ^.. 2), '^..';
is-deeply [1, 2].map(-> $a { 0 ^..^ $a }).List, (0 ^..^ 1, 0 ^..^ 2), '^..^';
is-deeply [1, 5].map(-> $a { $a (elem) @l }).List, (True, False), '(elem)';
is-deeply [1, 5].map(-> $a { @l ∋ $a }).List, (True, False), '∋';
is-deeply [1, 2].map(-> $a { so $a == 1 | 3 }).List, (True, False), '|';
is-deeply [1, 2].map(-> $a { so $a == 1 & 1 }).List, (True, False), '&';
is-deeply [1, 2].map(-> $a { so $a == (1 ^ 1) }).List, (False, False), '^';
is-deeply [1, Int].map(-> $a { $a // $k }).List, (1, 2), '//';
is-deeply [1, 0].map(-> $a { $a ?? $k !! $a }).List, (2, 0), '?? !!';

{
    my &f = -> $a { $a %% $k };
    is-deeply so(f(any(1, 2))), True, 'a junction threads through %%';
    isa-ok (-> $a { $a %% 0 })(4), Failure, '%% 0 is a Failure';
    dies-ok { (-> $a { $a gcd 'x' })(4) }, 'gcd of a string that is no number';
}

{
    my $c = 5;
    my $o = 9;
    my &f = -> $a { $a ?? $c !! $o };
    f(1) = 6;
    f(0) = 7;
    is-deeply ($c, $o), (6, 7), 'a branch answers its variable';
    my @m = (1, 0, 1).map(&f);
    $c = 100;
    is-deeply @m, [6, 7, 6], '... whose value an assigned map keeps';
    my $x = f(1);
    $x = 0;
    is $c, 100, '... and so does a stored result';
    $_++ for (1, 0).map(-> $a { $a ?? $c !! $o });
    is-deeply ($c, $o), (101, 8), '... which a loop over the map writes';
    my $u;
    my &g = -> $a { $u // $c };
    g(1) = 3;
    is $c, 3, 'so does the right side of //';
    is $u, Any, '... without touching the left';
    my Int $n = 3;
    is (-> Int $a { $a > 1 ?? $n !! $a })(2), 3, 'a typed variable';
    is (-> Int $a { $a > 1 ?? $n !! $a })(1), 1, '... or the parameter';
    throws-like { (-> $a { $a ?? $n !! 0 })(1) = 'x' }, X::TypeCheck::Assignment,
        'the assignment keeps the type of the variable';
}

{
    my $n = 0;
    my $m = 50;
    is-deeply (^3).map({ if $_ { $n = $_ } else { 5 } }).List, (5, 1, 2),
        'a branch that stores into its variable answers each value';
    is-deeply (^3).map(-> $a { $a ?? ($n = $a) !! 5 }).List, (5, 1, 2), '... in ?? !!';
    is-deeply (^3).map(-> $a { $n = $a; $a ?? $n !! $m }).List, (50, 1, 2), '... stored before';
    is-deeply (^3).sort(-> $a { $n = $a; $a ?? $n !! $m }), (1, 2, 0), '... as a sort key';
    my $u;
    is-deeply (1, 2).map(-> $a { $u // ($n = $a) }).List, (1, 2), '... after //';
}

{
    class P { has $.v }
    multi sub infix:<eqv>(P $a, P $b) { $a.v == $b.v }
    multi sub infix:<%%>(P $a, P $b) { 'user' }
    multi sub infix:<x>(P $a, $b) { 'userx' }
    multi sub infix:<gcd>(P $a, P $b) { 'usergcd' }
    multi sub infix:<before>(P $a, P $b) { $a.v < $b.v }
    my $p = P.new(v => 1);
    my $q = P.new(v => 1);
    is (-> $a { $a eqv $q })($p), True, 'a user eqv';
    is (-> $a { $a %% $q })($p), 'user', 'a user %%';
    is (-> $a { $a x 2 })($p), 'userx', 'a user x';
    is (-> $a { $a gcd $q })($p), 'usergcd', 'a user gcd';
    is (-> $a { $a before $q })($p), False, 'a user before';
    is [$p, $q].grep(-> P $a { $a eqv $q }).elems, 2, '... in a grep';
}

{
    my @f = (1, 2).map(-> $a { $a > 1 ?? { $a } !! $k });
    is @f[1](), 2, 'a branch that makes a closure';
    is @f[0], 2, '... beside one that ends in a variable';
}

is-deeply (-> $a { ($a xx *)[^3].List })(2), (2, 2, 2), 'xx *';
is-deeply [3, 4].grep(-> Int $a { $a %% $k && $a > 3 }).List, (4,), 'an operator inside a condition';
