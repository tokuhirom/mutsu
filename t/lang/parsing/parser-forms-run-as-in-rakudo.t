use v6;
use Test;

# What the forms parsed since #23182 do when they run.

plan 34;

# Assignment metaoperators and list targets.
{
    my ($a, $b) = 6, 4;
    ($a, $b) %%= 1;
    is-deeply ($a, $b), (True, Any), 'a list target of `%%=` takes the operator on the lists';
    my @x = 1, 2;
    @x «+»= 1;
    is-deeply @x, [2, 3], '`«+»=`';
    my @y = 1, 2;
    @y <<*>>= 4;
    is-deeply @y, [4, 8], '`<<*>>=`';
    my @z = 1, 2;
    my $c;
    @z »=» $c = 3;
    is-deeply @z, [3, 3], '`»=»` is itself an assignment';
}

# An assignment to what a tight logical answers.
{
    my %c = b => 1;
    my $s;
    $s = %c<a> // %c<b> = 2;
    is-deeply ($s, %c<b>), (2, 2), '`$s = X // Y = 2` writes through Y';
    1 && $s = 4 orelse 5;
    is $s, 4, '`1 && $s = 4 orelse 5`';
}

# Reductions inside brackets.
is-deeply [[+] 1, 2], [3], '`[[+] 1, 2]` is an array of one reduction';
is-deeply [[+] 1, 2, 3], [6], 'and takes the whole list';

# A conditional is tighter than a list infix.
is-deeply (1 ?? 2 !! 3 Z 4), ((2, 4),), '`?? !!` before `Z`';

# A bind as an argument is looser than the comma.
{
    sub count(*@l) { @l.elems }
    sub first-of($l) { $l.elems }
    my $a;
    is (first-of $a := 1, 2), 2, 'the bind takes the rest of the list';
    is-deeply $a, (1, 2), 'and binds it';
}

# Terms and calls.
{
    sub term:<|AB|> { 'ab' }
    is |AB|, 'ab', 'a term spelled with a prefix operator';
    sub p(|) { x => 3 }
    is-deeply {a => 1, p}, {a => 1, x => 3}, 'a word in a hash composer is a call';
    class Foo { our sub bar(&c) { c() + 1 } }
    my $x = Foo::bar { 1 };
    is $x, 2, 'a qualified call takes a block';
    $x = Foo::bar { 2 };
    is $x, 3, 'in an assignment too';
    is ½i.im, 0.5, 'an imaginary vulgar fraction';
    my $n = -5;
    is-deeply ($n.abs: if 1), 5, 'an empty colon list before a modifier';
    my @seen;
    @seen.push: .abs for -1, -2;
    is-deeply @seen, [1, 2], 'a colon list keeps its arguments';
    is infix:«%»(7, 4), 3, 'an operator name in French quotes';
    is infix:«&&»(7, 4), 4, 'and a doubled sigil';
}

# Anonymous roles.
{
    my $r = role :: does Callable { method m { 7 } };
    ok $r ~~ Callable, 'an anonymous role with a trait';
    is $r.m, 7, 'and its body';
}

# Statement prefixes and phasers as operands.
{
    is-deeply (react { done } // 1), 1, '`react { } // 1`';
    my @log;
    for 1..2 {
        LEAVE @log.push: "l$_" with 1 if 1;
    }
    is-deeply @log.elems, 2, 'a second modifier after a bare phaser';
    is-deeply ({ 1 }
        .WHAT).elems, 2, 'a block ending its line ends the statement';
}

# Quotes.
{
    my $x = 5;
    my @a = 1, 2;
    is "$(+@a)", '2', '`$( )` in a string';
    is qqx/echo a\/b/.chomp, 'a/b', 'an escaped delimiter in `qqx`';
    is qx/echo a/ ~ 1, "a\n1", 'an infix after `qx`';
    is qq:to<<E>>, "5\n", 'a heredoc delimiter in double angles';
    $x
    E
    is qq:to/END/, "5\n", 'blanks after a heredoc terminator';
    $x
    END  
    is ($_ ~~ s / a /b/ given my $ = 'a').Bool, True, 'blanks before an `s` delimiter';
}

# Regexes on the right of a smartmatch.
{
    is-deeply (quietly 'a' ~~ /a/ ~ ''), (quietly 'a' ~~ (/a/ ~ '')), 'an operator after the regex belongs to it';
}

# Imports from a class.
{
    class Q { sub dbl($x) is export { $x * 2 }; sub postfix:<j>($x) is export { $x * 3 } }
    import Q;
    is (dbl 4), 8, 'a class exports a sub';
    is 4j, 12, 'and an operator';
}
