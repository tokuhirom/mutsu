use Test;

# The code of an `EVAL` in a sub of a module sees a `my &z` of the module's
# body, as the sub itself does (#26170).

plan 26;

module M {
    my &z = { 3 };
    our &o = { 4 };
    my &infix:<zz> = { $^a + 10 * $^b };
    our sub plain     { EVAL 'z()' }
    our sub object    { EVAL '&z()' }
    our sub closure   { EVAL 'sub { z() }' }
    our sub in-block  { (1, 2).map({ EVAL 'z()' }).join }
    our sub in-thread { await start { EVAL 'z()' } }
    our sub nested    { EVAL 'EVAL "z()"' }
    our sub operator  { EVAL '1 zz 2' }
    our sub package   { EVAL 'o()' }
    our sub by-name   { ::('&z')() }
    our sub own       { my &z = { 9 }; EVAL 'z()' }
    our sub parameter(&z) { EVAL 'z()' }
    our sub assign    { EVAL '&z = { 7 }'; z() }
    our sub read      { z() }
    my sub inner      { EVAL 'z()' }
    our sub through   { inner() }
    module N { our sub deep { EVAL 'z()' } }
}

{
    my &z = { 'caller' };
    is M::plain(), 3, 'a call in the EVAL';
    is M::object(), 3, 'the code object';
    is M::closure()(), 3, 'a sub that the EVAL makes';
    is M::in-block(), '33', 'an EVAL in a block';
    is M::in-thread(), 3, 'an EVAL in a thread';
    is M::nested(), 3, 'an EVAL in an EVAL';
    is M::operator(), 21, 'an operator';
    is M::package(), 4, 'an `our` variable';
    is M::by-name(), 3, 'a look-up by name';
    is M::own(), 9, 'a variable of the sub is nearer';
    is M::parameter({ 8 }), 8, 'so is a parameter';
    is M::through(), 3, 'a sub called from a sub';
    is M::N::deep(), 3, 'a module in the module';
    is M::assign(), 7, 'an assignment in the EVAL';
    is M::read(), 7, '... is seen by the other subs';
    is M::plain(), 7, '... and by the next EVAL';
    is z(), 'caller', 'the variable of the caller is left alone';
}

module Blocks {
    { my &z = { 5 }; our sub f { EVAL 'z()' } }
}
is Blocks::f(), 5, 'a variable of a block of the module';

class C {
    my &z = { 6 };
    method m { EVAL 'z()' }
    our sub s { EVAL 'z()' }
}
is C.m, 6, 'in a method';
is C::s(), 6, 'in a sub of a class';

sub z { 'routine' }
is M::plain(), 7, 'beside a routine of the file';
is z(), 'routine', '... which is left alone';

# A routine of a nearer scope hides the variable.
my &w = { 'variable' };
sub own { my sub w { 'own' }; (EVAL 'w()'), ::('&w')() }
is own(), ('own', 'own'), 'a routine of the sub hides a variable of the file';
is w(), 'variable', '... and only there';

module H {
    my &w = { 'body' };
    our sub g { if 1 { my sub w { 'inner' }; return (EVAL 'w()'), ::('&w')() } }
    our sub h { (EVAL 'w()'), ::('&w')() }
}
is H::g(), ('inner', 'inner'), 'one of a block in a sub hides that of the package';
is H::h(), ('body', 'body'), '... and only there';
