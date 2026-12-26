use Test;

# A scalar of a definite type without an initializer is refused when the program
# is compiled, wherever it stands (#24318).

plan 34;

for 'my Int:D $y', 'state Int:D $y', 'our Int:D $y', 'if 0 { my Int:D $y }',
    'sub f { my Int:D $y }', 'try { my Int:D $y }', '(my Int:D $y) = 3',
    'my Int:D $y if 0', 'my Int:D(Str) $y', 'my int:D $y', 'my $y of Int:D',
    'my (Int $a, $b); my Int:D $y', 'subset P of Int; my P:D $y',
    'class C { my C:D $y }', 'my Int:D $*y' -> $code {
    throws-like $code, X::Syntax::Variable::MissingInitializer, "refused: $code",
        what => 'variable';
}

my $ran = False;
try EVAL '$ran = True; if 0 { my Int:D $y }';
is $ran, False, 'nothing of the unit has run';

throws-like 'use variables :D; if 0 { my Int $y }',
    X::Syntax::Variable::MissingInitializer, 'the smiley of the pragma',
    type => 'Int:D', implicit => ':D by pragma';
throws-like 'use variables :D; our Int $y',
    X::Syntax::Variable::MissingInitializer, 'the pragma and our';
is EVAL('use variables :D; my int $y; $y'), 0, 'a native type has a value to start with';
is-deeply EVAL('use variables :D; my Int ($x, $y); $x'), Int, 'the pragma and a list';
is-deeply EVAL('{ use variables :D }; my Int $y; $y'), Int, 'the pragma ends with its block';
is EVAL('use variables :D; my Int $y is default(3); $y'), 3, 'the pragma and a default';

{
    my Int:D ($x, $y);
    is-deeply $x, Int, 'a variable of a list may stay empty';
    lives-ok { $x = 3 }, 'and takes a value';
    dies-ok { $x = Int }, 'which has to be definite';
}
{
    our Int:D ($p, $q);
    is-deeply $p, Int, 'the same with our';
}
{
    our Int:U $u;
    is-deeply $u, Int, 'our Int:U holds Int';
}
{
    my Int:D $d is default(3);
    is $d, 3, 'a default is a value';
}
{
    my Int:D $c .= new;
    is $c, 0, 'so is .=';
}
{
    my Int:D $m = 5 if 0;
    pass 'an initializer that did not run';
}
{
    sub captured(::T $a) { my T:D $t; $t }
    is-deeply captured(3), Int, 'a captured type is not known to be definite';
    my role R[::T] { method m { my T:D $t; $t } }
    is-deeply R[Int].new.m, Int, 'nor is the parameter of a role';
}
lives-ok { EVAL 'my Int:D @a; my Int:D %h; my Int:D &f' }, 'containers have a value';
is EVAL('my Int:D() $y; 5'), 5, 'a coercion from Any';
