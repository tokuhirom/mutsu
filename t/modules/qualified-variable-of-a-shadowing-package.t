use Test;

# `P` in `$P::q` is the package that the code around it declares as `P`, also
# where another one of that name is global (#24689).

plan 32;

class C {
    our $q = 1;
    our @a = 1;
    our %h = a => 1;
    our sub f { 'global' }
}
sub global-q { $C::q }
sub global-f { C::f() }

{
    my class C {
        our $q = 5;
        our @a = 2;
        our %h = b => 2;
        our sub f { 'own' }
    }
    is $C::q, 5, 'a read';
    is global-q(), 1, '... and one of a sub written outside the block';
    $C::q++;
    is $C::q, 6, '++';
    ++$C::q;
    $C::q += 2;
    is $C::q, 9, '+=';
    $C::q .= succ;
    is $C::q, 10, '.=';
    ($C::q, my $z) = 3, 4;
    is $C::q, 3, 'a list assignment';
    {
        temp $C::q = 4;
        is $C::q, 4, 'temp';
    }
    is $C::q, 3, '... which ends with its block';
    my $r := $C::q;
    $r = 7;
    is $C::q, 7, 'a variable bound to it';
    (1..2).map({ $C::q++ }).eager;
    is $C::q, 9, 'a block of .map';
    is EVAL('$C::q'), 9, 'EVAL';
    EVAL '$C::q = 8';
    is $C::q, 8, '... and a store in one';
    @C::a = 3;
    push @C::a, 4;
    @C::a[2] = 5;
    is-deeply @C::a, [3, 4, 5], 'an array';
    %C::h<c>++;
    %C::h<b>:delete;
    is-deeply %C::h, { c => 1 }, 'a hash';
    is C::f(), 'own', 'a sub';
    is global-f(), 'global', '... and a call written outside the block';
}
is $C::q, 1, 'the global scalar is as it was';
is-deeply @C::a, [1], '... the array';
is-deeply %C::h, { a => 1 }, '... the hash';
is C::f(), 'global', '... the sub';

{
    my class C { }
    nok $C::q.defined, 'a lexical class without the variable hides the global one';
    dies-ok { C::f() }, '... and the sub';
}

package P {
    our $q = 1;
    our constant c = 'global';
    our proto p(|) { * }
    multi p(Int $x) { 'global' }
}
{
    my package P {
        our $q = 2;
        our constant c = 'own';
        our proto p(|) { * }
        multi p(Int $x) { 'own' }
    }
    is P::c, 'own', 'a constant';
    is P::p(1), 'own', 'a proto';
    is $GLOBAL::P::q, 1, '$GLOBAL::P::q is the global one';
    $GLOBAL::P::q = 3;
    is $P::q, 2, '... also in a store';
    is GLOBAL::P::p(1), 'global', '... and in a call';
    is ::('P::c'), 'own', 'an indirect name';
    is ::('GLOBAL::P::c'), 'global', '... with GLOBAL';
}
is $P::q, 3, 'the store reached the global one';

module M {
    class In { our $q = 1 }
    { my class In { our $q = 5 } }
    is $In::q, 1, 'a class of a module after a block with its own';
    $In::q = 2;
}
is $M::In::q, 2, '... and a store there';

# vim: expandtab shiftwidth=4
