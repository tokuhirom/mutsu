use Test;

# The arguments of a declaration's type are read while it is compiled: literals,
# types and lists of them have a value, anything to compute is refused.

plan 43;

role P[$a] { method a { $a } }

{
    my P[1e3] $num;
    my P[<a>] $word;
    my P[<1>] $allomorph;
    my P[<a b>] $words;
    my P[0x1F] $hex;
    my P[1_000] $long;
    my P[(a => 1, 2)] $pairs;
    my P[(1, <a b>)] $nested;
    my P[(1,)] $one;
    my P[(1;)] $single;
    my P[(Int;)] $terminated;
    my P[("a;b", 2)] $quoted;
    is-deeply $single.a, 1, 'a trailing statement terminator is allowed';
    is-deeply $terminated.a, Int, 'the terminator is not part of the type name';
    is $quoted.a[0], 'a;b', 'a quoted semicolon does not separate statements';
    is-deeply $num.a, 1e3, 'a Num';
    is $word.a, 'a', 'a word';
    is $allomorph.a.^name, 'IntStr', 'a word that is a number';
    is-deeply $words.a.list, ('a', 'b'), 'words';
    is-deeply $hex.a, 31, 'a hexadecimal number';
    is-deeply $long.a, 1000, 'a number with an underscore';
    is $pairs.a.elems, 2, 'a list with a pair';
    is-deeply $pairs.a[0], (a => 1), '... keeps the pair';
    is-deeply $nested.a[1].list, ('a', 'b'), 'words in a list';
    is-deeply $one.a.list, (1,), 'a list of one';
}
{
    my P[(Int, Str)] $types;
    my P[Int] $type;
    is-deeply $types.a.list, (Int, Str), 'a list of types';
    is-deeply $type.a, Int, 'a type';
}

sub refused($code, $what) {
    throws-like "role P[\$a] \{ \}; $code", Exception, $what,
        message => /'Cannot do compile time parameterization with these args'/;
}
refused 'my P[1 + 2] $v', 'an infix';
refused 'my P[1/2] $v', 'a division';
refused 'my P[-1] $v', 'a prefix';
refused 'my P[!True] $v', 'a negation';
refused 'my P["a" ~ "b"] $v', 'a concatenation';
refused 'my P["x".uc] $v', 'a method call';
refused 'my P[[1, 2]] $v', 'an array';
refused 'my P[{a => 1}] $v', 'a hash';
refused 'my P[()] $v', 'an empty list';
refused 'my P[(1; 2)] $v', 'two statements';
refused 'my P[(1, 2; 3)] $v', 'a list followed by another statement';
refused 'my P[((1; 2), 3)] $v', 'several statements nested inside a list';
refused 'my P[(;1)] $v', 'a leading empty statement';
refused 'my P[(1;;)] $v', 'an extra empty statement';
refused 'my P[(a => 1)] $v', 'a pair in parentheses';
refused 'my P[*] $v', 'a Whatever';
refused 'my P[now] $v', 'a term that runs';
refused 'my P[1i] $v', 'a complex number';
refused 'my P[(1, 2i)] $v', 'a complex number in a list';
refused 'my P[(1, 1 + 2)] $v', 'an element of a list';
refused 'our P[1 + 2] $v', 'of an our variable';
refused 'my (Int $u, P[1 + 2] $v)', 'of a variable in a list';
refused 'my $c = -> P[1 + 2] $v { }', 'of a pointy block';
refused 'for 1 -> P[1 + 2] $v { }', 'of a loop';
refused 'sub f(P[1 + 2] $v) { }', 'of a parameter';
refused 'sub f(--> P[1 + 2]) { }', 'of a return type';
refused 'class C { has P[1 + 2] $.v }', 'of an attribute';
lives-ok { EVAL 'role Q[$a] { }; class C does Q[1 + 2] { }; Q[1 + 2].new' },
    'a term and a composed role compute their arguments';
