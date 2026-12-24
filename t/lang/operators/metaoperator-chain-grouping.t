use Test;

# #23505: metaoperators over chains, sequential reductions, assignment
# operators named as routines, and Whatever operands of `X`/`Z`.

plan 64;

# A comparison chains under `Z` and `X`, `**` and `=>` group to the right.
is-deeply ((1,2) Z< (3,1) Z< (5,5)).List, (True, False), 'Z< chains';
is-deeply [Z<]((2,), (7,), (3,)).List, (False,), '[Z<] chains';
is-deeply ([X<] (1,2),(2,3),(3,4)).List,
    (True, True, False, True, False, False, False, True), '[X<] chains';
is-deeply ((1,) Zeq (1,) Zeq (1,)).List, (True,), 'Zeq chains';
is-deeply ([X~~] (1,),(1,),(1,)).List, (True,), '[X~~] chains';
is-deeply ((2,) Z** (3,) Z** (2,)).List, (512,), 'Z** groups to the right';
is-deeply ([X**] (2,),(3,),(2,)).List, (512,), '[X**] groups to the right';
is-deeply ((1,) Z=> (2,) Z=> (3,)).List, (1 => (2 => 3),), 'Z=> groups to the right';
is-deeply ((10,) Z- (3,) Z- (2,)).List, (5,), 'Z- groups to the left';
is-deeply ([Z!==] (1,),(2,),(1,)).List, (False,), '[Z!==]';
is-deeply ([Z..] (1,),(2,)).List, (1..2,), '[Z..]';

# Scans apply the operator to each prefix of the operands.
is-deeply ([\X~] (1,2),(3,4)).map(*.List).List, (("12",), <13 14 23 24>).map(*.List».Str.List).List,
    '[\X~] over lists';
is ([\Z~] 1,2,3).gist, '((1) (12) (123))', '[\Z~] over items';
is ([\X~] "a").gist, '((a))', '[\X~] over one item';
is ([\Z] (1,2),(3,4)).gist, '(((1 2)) ((1 3) (2 4)))', '[\Z]';
is ([X~] 1).gist, '(1)', '[X~] over one item';
is ([Z+] ()).gist, '()', '[Z+] over nothing';

# A deferred `.map` or `.grep` operand of a longer chain is read.
is ((1,2) X (3,4).map(*+1) X (5,6).grep(5)).elems, 4, 'X chain with .map and .grep';
is ((1,2) Z (3,4).map(*+1) Z (5,6).map(* * 2)).gist, '((1 4 10) (2 5 12))', 'Z chain with .map';
is ((1,2) X+ (3,4).map(*+1) X+ (5,6).grep(5)).gist, '(10 11 11 12)', 'X+ chain with .map';
is ([X+] (1,2).map(*+1), (3,4).map(*+1)).gist, '(6 7 7 8)', '[X+] with .map';

# `S` is the sequential metaoperator.
is ([S+] 1,2,3), 6, '[S+]';
is ([S-] 10,2,3), 5, '[S-]';
is ([S**] 2,3,2), 512, '[S**]';
is ([\S+] 1,2,3).gist, '(1 3 6)', '[\S+]';
is ([S[+]] 1,2), 3, '[S[+]]';
is ([Smax] 3,9,2), 9, '[Smax]';

# A type name before a metaoperator over a word infix.
is (Int Xandthen (1,)).gist, '()', 'Int Xandthen';
is (Int Xorelse (5,)).gist, '(5)', 'Int Xorelse';
is (Int Xor (1,)).gist, '(1)', 'Int Xor';
is ((1,2) Xnotandthen (3,)).gist, '()', 'Xnotandthen drops defined items';
is ((Int,2) Znotandthen (3,4)).gist, '(3)', 'Znotandthen';
is-deeply infix:<notandthen>(3,5), Empty, 'infix:<notandthen> of a defined value';

# Structural operators do not reduce.
for '[..] 1,2', '[^..] 1,2', '[but] 1,2', '[does] 1', '[\..] 1,2' -> $code {
    throws-like $code, X::Syntax::CannotMeta, "$code does not reduce";
}

# `R,` reverses a list.
is (1 R, 2 R, 3).gist, '(3 2 1)', 'R, chain';
{
    my @a = 1,2;
    my @b = 3,4;
    @a [R,]= @b;
    is @a.elems, 2, '[R,]= makes a two-element list';
    is-deeply @a[0], [3,4], '... that starts with the right side';
}

# An assignment operator named as a routine writes to its first argument.
{
    my $x = 5;
    is infix:<+=>($x, 3), 8, 'infix:<+=> returns the result';
    is $x, 8, '... and assigns it';
    &infix:<*=>($x, 2);
    is $x, 16, '&infix:<*=>(...)';
    my &f = &infix:<~=>;
    f($x, 'a');
    is $x, '16a', 'a held &infix:<~=>';
    my $u;
    infix:<+=>($u, 3);
    is $u, 3, 'over an undefined variable';
    my @a = 1,2;
    infix:<+=>(@a[3], 5);
    is-deeply @a[3], 5, 'over an element that does not exist';
    my %h = k => 'a';
    infix:<x=>(%h<k>, 3);
    is %h<k>, 'aaa', 'over a hash element';
    my @m = 1,2;
    @m.map: { infix:<*=>($_, 3) };
    is-deeply @m, [3,6], 'over the topic of a .map';
    my @p = 1,2;
    @p >>[&infix:<+=>]>> 1;
    is-deeply @p, [2,3], 'under a hyper';
    throws-like { infix:<+=>(5, 3) }, Exception, message => /immutable/, 'over a literal';
    throws-like { infix:<+=>($x) }, Exception, message => /'Too few positionals'/, 'too few arguments';
}
{
    sub infix:<-=>($a, $b) { "mine $a $b" }
    my $x = 1;
    is infix:<-=>($x, 2), 'mine 1 2', 'a declared infix:<-=> is called';
    is $x, 1, '... and nothing is assigned';
}

# A `*` operand makes a WhateverCode.
is (* Z+ *)((1,2),(3,4)).gist, '(4 6)', '* Z+ *';
is (* X *)((1,2),(3,4)).gist, '((1 3) (1 4) (2 3) (2 4))', '* X *';
is ((1,2) Z * Z (5,6))((3,4)).gist, '((1 3 5) (2 4 6))', '(1,2) Z * Z (5,6)';
is (1,2,3).map(* X+ 1).gist, '((2) (3) (4))', '.map(* X+ 1)';
is ((1,2) Z* 3, *).gist, '(3 6)', 'a trailing * still extends a list';

# In a comma list the whole level is the operand, on either side of a `*`.
is (1,2 X~ * X~ 3,4)(<a b>).gist, '(1a3 1a4 1b3 1b4 2a3 2a4 2b3 2b4)', '1,2 X~ * X~ 3,4';
is (1,2,* Z 3,4,5 Z 6,7,8).gist, '((1 3 6) (2 4 7) (2 5 8))', 'a * that ends the left list extends it';
is ((1 X+ *), 5)[0](3).gist, '(4)', 'a parenthesized one stays an element';
is (<a b c> Z~ 1 xx *).gist, '(a1 b1 c1)', '1 xx * is no placeholder';

# `>>.[1;0]` reads each element as `.[1;0]` does.
{
    my @a = [1,8,1],[0,[7,1]];
    is @a>>.[1;0].gist, '(8 7)', '>>.[1;0]';
}
