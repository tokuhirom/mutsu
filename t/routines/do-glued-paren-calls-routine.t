use Test;

# `do(...)` with the paren glued on calls a routine named `do`; `do (...)`,
# `do EXPR` and `do { }` stay the statement prefix. From Math::RungeKutta,
# whose `rk-integrate` takes a `:&do` callback and calls `do($t, @values)`.

plan 7;

sub with-callback(:&do = sub ($x) { "default $x" }) { do(42) }
is with-callback(:do(-> $x { "named $x" })), 'named 42', 'a :&do parameter is called by do(...)';
is with-callback(), 'default 42', 'the :&do default is called by do(...)';

{
    my &do = -> $a, @b { "lex $a @b[]" };
    is do(7, [1, 2]), 'lex 7 1 2', 'a my &do lexical is called by do(...)';
}

{
    sub do($a) { "sub $a" }
    is do(4), 'sub 4', 'a sub named do is called by do(...)';
    is (do (1 + 2)), 3, 'do with a space before the paren is still the prefix';
}

is (do 5), 5, 'do EXPR is the prefix';
is (do { 6 }), 6, 'do BLOCK is the prefix';
