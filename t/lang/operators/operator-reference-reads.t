use Test;

# `&[op]` / `&infix:<op>` names the operator that is visible where it is read,
# however often the same name was read before.

sub by(\a, \b, :&cmp = &[cmp]) { cmp(a, b) }
sub plus { &infix:<+> }
sub neg { &prefix:<-> }

{
    for ^4 {
        is by(1, 2), Less, 'a default';
        is by(1, 2, :cmp(&[leg])), Less, 'another operator';
        is plus()(2, 3), 5, '&infix:<+>';
        is neg()(2), -2, '&prefix:<->';
        is &[+].name, 'infix:<+>', 'its name';
        ok &[+] === &[+], 'one object';
        is (3, 1, 2).sort(&[<=>]).join, '123', 'in a sort';
    }
}

{
    my @seen;
    sub here { &[+] }
    for ^3 {
        @seen.push: here()(1, 2);
        {
            sub infix:<+>($a, $b) { "own $a $b" }
            @seen.push: &[+](1, 2);
            @seen.push: here()(1, 2);
        }
        @seen.push: &[+](1, 2);
    }
    is-deeply @seen, [|(3, 'own 1 2', 3, 3) xx 3], 'an operator of an inner block';
}

{
    my @seen;
    for ^3 -> $i {
        my &infix:<+> = -> $a, $b { "var $i" };
        @seen.push: &infix:<+>(1, 2);
        @seen.push: plus()(1, 2);
    }
    is-deeply @seen, ['var 0', 3, 'var 1', 3, 'var 2', 3], 'a variable of that name';
}

{
    sub taking(&infix:<+>) { &infix:<+>(1, 2) ~ plus()(1, 2) }
    is taking({ "$^a-$^b" }), '1-23', 'a parameter of that name' for ^2;
}

{
    class Money { has $.n }
    sub add { &[+](Money.new(:1n), Money.new(:2n)) }
    sub three { &[+](1, 2) }
    is three(), 3, 'before a candidate runs';
    multi sub infix:<+>(Money $a, Money $b) { "money {$a.n + $b.n}" }
    is &[+](Money.new(:1n), Money.new(:2n)), 'money 3', 'a candidate of the program' for ^2;
    is &[+](1, 2), 3, 'beside the built-in one' for ^2;
}

{
    is &[-](3, 1), 2, 'before an EVAL';
    is EVAL('sub infix:<->($a, $b) { "eval" }; &[-](3, 1)'), 'eval', 'one of an EVAL';
    is &[-](3, 1), 2, 'after it';
    is EVAL('&[-](3, 1)'), 2, 'and in another';
}

{
    sub mul { &[*] }
    is mul()(2, 3), 6, 'before a wrap';
    my $h = &infix:<*>.wrap(-> |c { callsame() + 100 });
    is mul()(2, 3), 106, 'a wrapped operator';
    &infix:<*>.unwrap($h);
    is mul()(2, 3), 6, 'and unwrapped';
}

{
    package P { our sub infix:<%%>($a, $b) { 'P' }; our sub get { &[%%] } }
    is P::get()(4, 2), 'P', 'an operator of a package' for ^2;
    is &[%%](4, 2), True, 'which is not the one outside' for ^2;
}

{
    my @r = await (^4).map: { start { (^50).map({ &[+]($_, 1) }).sum } };
    is-deeply @r, [1275 xx 4], 'read by several threads';
}

done-testing;
