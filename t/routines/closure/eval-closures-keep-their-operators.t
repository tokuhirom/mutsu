use Test;

# A closure that an EVAL or a block returns calls the subs and operators
# declared beside it, after that scope has ended (#23952).
# Every expected value was checked against rakudo.

plan 31;

is (EVAL 'sub ff($a) { $a * 100 }; -> { ff 2 }')(), 200, 'listop call of a sub of the EVAL';
is (EVAL 'sub infix:<§>($a, $b) { $a * 100 + $b }; -> { 1 § 2 }')(), 102, 'infix of the EVAL';
is-deeply (EVAL 'sub infix:<§>($a, $b) { $a * 100 + $b }; (^2).map({ 1 § 2 })').List, (102, 102),
    'infix of the EVAL in a lazy map';
is (EVAL 'sub prefix:<§>($a) { $a * 100 }; -> { § 2 }')(), 200, 'prefix of the EVAL';
is (EVAL 'sub postfix:<§>($a) { $a * 100 }; -> { 2§ }')(), 200, 'postfix of the EVAL';

{
    sub h { 1 }
    my &k = EVAL 'sub h { 42 }; -> { h() }';
    is k(), 42, 'the sub of the EVAL hides the outer one in its closure';
    is h(), 1, 'and only there';
}
is (EVAL 'sub h { 42 }; sub g { h() }; &g')(), 42, 'a sub of the EVAL calls its sibling';
is (EVAL 'my $n = 0; sub h { ++$n }; -> { h(); h() }')(), 2, 'the sub keeps its own variable';
is (EVAL 'sub h { 42 }; class { method m { h() } }').m, 42, 'a method of a class of the EVAL';
{
    my &k = EVAL 'multi h(1) { "one" }; multi h($) { "any" }; -> $x { h($x) }';
    is k(1) ~ k(2), 'oneany', 'a multi of the EVAL';
}
is (EVAL 'sub h { 42 }; gather { take h() }')[0], 42, 'a gather of the EVAL';
lives-ok { (EVAL 'use Test; -> { is-deeply 1, 1, "called through the closure" }')() },
    'a routine that the EVAL imports';

{
    my $d = do { sub infix:<§>($a, $b) { $a * 100 + $b }; -> { 1 § 2 } };
    is $d(), 102, 'infix of a do block';
}
{
    my $d;
    { sub prefix:<¤>($a) { $a * 100 }; $d = -> { ¤2 } }
    is $d(), 200, 'prefix of a block';
}
{
    my $d;
    { sub postfix:<¤>($a) { $a * 100 }; $d = -> { 2¤ } }
    is $d(), 200, 'postfix of a block';
}
{
    sub f($n) { sub infix:<§>($a, $b) { $n + $a * 100 + $b }; -> { 1 § 2 } }
    my $d = f(5);
    f(6);
    is $d(), 107, 'infix of a sub, per activation';
}

{
    # Metaoperators find the operator by its spelling when they run.
    my %d;
    {
        sub infix:<§>($a, $b) { "($a,$b)" }
        sub prefix:<¤>($a) { "<$a>" }
        sub postfix:<¤>($a) { "[$a]" }
        %d = reduce => -> { [§] 1, 2, 3 },
             reverse => -> { 1 R§ 2 },
             cross => -> { ((1, 2) X§ (3, 4)).join(' ') },
             zip => -> { ((1, 2) Z§ (3, 4)).join(' ') },
             hyper => -> { ((1, 2) »§« (3, 4)).join(' ') },
             assign => -> { my $x = 1; $x §= 2; $x },
             prefix => -> { (¤«(1, 2)).join(' ') },
             postfix => -> { ((1, 2)»¤).join(' ') };
    }
    is %d<reduce>(), '((1,2),3)', 'reduction';
    is %d<reverse>(), '(2,1)', 'R';
    is %d<cross>(), '(1,3) (1,4) (2,3) (2,4)', 'X';
    is %d<zip>(), '(1,3) (2,4)', 'Z';
    is %d<hyper>(), '(1,3) (2,4)', 'hyper infix';
    is %d<assign>(), '(1,2)', 'assignment';
    is %d<prefix>(), '<1> <2>', 'hyper prefix';
    is %d<postfix>(), '[1] [2]', 'hyper postfix';
}
{
    my &k = EVAL 'sub ev($n) { $n ?? od($n - 1) !! "even" }; sub od($n) { $n ?? ev($n - 1) !! "odd" }; &ev';
    is k(3) ~ k(4), 'oddeven', 'subs of the EVAL that call each other';
    &k = EVAL 'sub h($n) { $n ?? h($n - 1) !! 42 }; &h';
    is k(3), 42, 'a recursive sub of the EVAL';
}

# An END runs when every scope has ended.
sub ends(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :merge;
    $p.out.slurp(:close).lines.join('|')
}
is ends(q[EVAL 'use Test; END { is 1, 1, "seen" }']), 'ok 1 - seen',
    'an END of an EVAL calls what the EVAL imports';
is ends(q[EVAL 'use Test; EVAL q<END { is 1, 1, "seen" }>']), 'ok 1 - seen',
    'an END of an EVAL in it does so too';
is ends(q[{ use Test; EVAL 'END { is 1, 1, "seen" }' }]), 'ok 1 - seen',
    'and an END of an EVAL in a block that imports';
