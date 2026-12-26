use Test;

# `P::I` in a type position means the `P` of the scope that wrote it, also when
# the caller declares a `my package P` (#24689).

plan 26;

package P {
    class I { method z { 4 } }
    subset Big of Int where * > 3;
}

sub param(P::I $x) { $x.z }
sub defined-param(P::I:D $x) { $x.z }
sub variable { my P::I $x = P::I.new; $x.z }
sub matches($x) { $x ~~ P::I }
sub returns(--> P::I) { P::I.new }
sub chosen($x) { given $x { when P::I { 'in' }; default { 'out' } } }
sub big(P::Big $x) { $x }
multi many(P::I $x) { 'P::I' }
multi many($x) { 'other' }
class C {
    has P::I $.one;
    has P::I @.list;
    method word { P::I.z }
    method param(P::I $x) { $x.z }
}
my @typed of P::I = P::I.new;
my $o = P::I.new;
{
    my package P {
        our class I { method z { 9 } }
        our subset Big of Int where * > 30;
    }
    is param($o), 4, 'a parameter';
    is defined-param($o), 4, 'a parameter with a smiley';
    dies-ok { param(P::I.new) }, 'which refuses the type of the caller';
    is variable(), 4, 'a variable';
    ok matches($o), 'a smartmatch';
    nok matches(P::I.new), 'against another type';
    is returns().z, 4, 'a return type';
    is chosen($o), 'in', 'a when';
    is big(5), 5, 'a subset';
    is many($o), 'P::I', 'a multi candidate';
    is many(P::I.new), 'other', 'that is not chosen for another type';
    is C.word, 4, 'a word in a method';
    is C.param($o), 4, 'a parameter of a method';
    is C.new(one => $o).one.z, 4, 'an attribute';
    is C.new(list => [$o]).list.elems, 1, 'the elements of an attribute';
    dies-ok { C.new(one => P::I.new) }, 'which refuses the type of the caller';
    dies-ok { @typed.push(P::I.new) }, 'an element of another type';
    is @typed.elems, 1, 'is not stored';
}
is param($o), 4, 'after the block';

# The block's own package wins inside it.
class Q::I { method z { 4 } }
{
    my package Q { our class I { method z { 9 } } }
    sub made(--> Q::I) { Q::I.new }
    is made().z, 9, 'a return type of the block';
    class D {
        has Q::I $.a;
        method word { Q::I.z }
        method param(Q::I $x) { $x.z }
    }
    is D.word, 9, 'a word in a class of the block';
    is D.param(Q::I.new), 9, 'a parameter there';
    is D.new(a => Q::I.new).a.z, 9, 'an attribute there';
    my @l of Q::I = Q::I.new;
    is @l[0].z, 9, 'the elements of an array';
    is @l.elems, 1, 'one of them';
}
is Q::I.new.z, 4, 'outside it the program has its own';
