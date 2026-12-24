use Test;

# The signature, arity and count of built-in routines and operators (#23758).

plan 38;

sub answers($routine, $arity, $count, $signature) {
    subtest $signature => {
        plan 3;
        is $routine.arity, $arity, 'arity';
        is $routine.count, $count, 'count';
        is $routine.signature.gist, $signature, 'signature';
    }
}

answers &uc,        1, 1,   '($, *%)';
answers &atan2,     1, 2,   '($, $?, *%)';
answers &join,      0, Inf, '($?, |)';
answers &say,       0, Inf, '(|)';
answers &sleep,     0, 1,   '($?, *%)';
answers &pair,      2, 2,   '(Mu, Mu, *%)';
answers &defined,   1, 1,   '(Mu, *%)';
answers &substr,    1, 3,   '($, $?, $?, *%)';
answers &infix:<+>, 0, 2,   '($?, $?, *%)';
answers &infix:<~>, 0, Inf, '(|)';
answers &infix:<..>, 2, 2,  '($, $, *%)';
answers &infix:<but>, 1, Inf, '(Mu, |)';
answers &prefix:<->, 1, 1,  '($, *%)';
answers &postfix:<++>, 1, 1, '(Mu, *%)';

# What takes a routine by its count still takes these.
is <b a>.sort(&uc), <a b>, 'sort by a mapper';
is <b a>.sort(&infix:<cmp>), <a b>, 'sort by a comparator';
is (3, 1, 2).sort(&infix:<->), (1, 2, 3), 'sort by a difference';
is (1, 2, 3).reduce(&infix:<+>), 6, 'reduce with an operator';
is <a b c>.reduce(&join), 'c', 'reduce with join';
is <aa b>.max(&chars), 'aa', 'max by a mapper';
is (&uc o { $_ ~ 'x' })('a'), 'AX', 'composition';

# A parameter that is only a type
is :(Int $).gist, '(Int)', 'gist of a bare type';
is :(Int $).raku, ':(Int $)', 'raku of a bare type';
is :(Int:D $, Str $x).gist, '(Int:D, Str $x)', 'beside a named one';
is :(Array[Int] $).gist, '(Array[Int] $)', 'a parameterized type keeps the $';
is :(Int(Str) $).gist, '(Int(Str) $)', 'a coercion type keeps the $';
is :(Int $?).gist, '(Int $?)', 'an optional one keeps the $';
is :(Int $ --> Str).gist, '(Int --> Str)', 'with a return type';

# A named argument that no candidate takes
sub refused(&code, $call) {
    try code();
    is $!.message.lines[0], "Cannot resolve caller $call; none of these signatures matches:", $call;
}
refused { sin(1, :b) },           'sin(Int:D, :b)';
refused { chr("a", :x) },         'chr(Str:D, :x)';
refused { pair("a", 1, :b) },     'pair(Str:D, Int:D, :b)';
refused { uc("a", :b(2)) },       'uc(Str:D, :b(Int))';
refused { lc("a", :!b) },         'lc(Str:D, :!b)';
refused { join(",", 1, :b) },     'join(Str:D, Int:D, :b)';
refused { elems(1, :b) },         'elems(Int:D, :b)';
is index("aBc", "b", :i), 1, 'a named argument that one candidate takes';
is hash("a", 1, :b), { a => 1, b => True }, 'a routine that takes any';
is join(",", (a => 1)), "a\t1", 'a positional Pair is no named argument';
