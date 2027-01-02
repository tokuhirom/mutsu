use Test;

# `temp` and `let` save a code variable (#26171).

plan 21;

my &z = { 1 };
sub read { z() }

sub assigned { temp &z = { 2 }; z() ~ read() }
is assigned(), '22', 'an outer variable, seen by other code too';
is z(), 1, '... is put back';

sub saved { temp &z; &z = { 3 }; z() }
is saved(), 3, 'a save and an assignment after it';
is z(), 1, '... is put back';

{ temp &z = { 4 }; is z(), 4, 'in a block' }
is z(), 1, '... is put back';

my $closure = { temp &z = { 5 }; z() };
is $closure(), 5, 'in a closure';
is z(), 1, '... is put back';

sub dies { temp &z = { 6 }; die 'x' }
try dies();
is z(), 1, 'an exception puts it back';

sub again($n) { temp &z = { $n }; $n ?? again($n - 1) ~ z() !! z() }
is again(2), '012', 'a recursive sub';
is z(), 1, '... is put back';

sub keeps { let &z = { 7 }; True }
keeps();
is z(), 7, '`let` keeps the value of a block that succeeds';
sub fails { let &z = { 8 }; die 'x' }
try fails();
is z(), 7, '... and puts back that of one that fails';

sub own { my &y = { 1 }; my $c = { temp &y = { 2 }; y() }; $c() ~ y() }
is own(), '21', 'a variable of a sub';

module M {
    my &m = { 3 };
    our sub f { temp &m = { 4 }; m() }
    our sub g { m() }
}
is M::f() ~ M::g(), '43', 'a variable of a module';

is EVAL('temp &z = { 9 }; z()'), 9, 'in an EVAL';
is z(), 7, '... is put back';

sub routine { 1 }
throws-like { temp &routine }, X::Localizer::NoContainer, 'a routine is refused';
throws-like { temp &say }, X::Localizer::NoContainer, '... and a built-in one';
sub parameter(&p) { temp &p = { 2 } }
throws-like { parameter({ 1 }) }, X::Localizer::NoContainer, '... and a parameter';

sub wrong { temp &z = 5 }
throws-like { wrong() }, X::TypeCheck::Assignment, 'a value that is no code is refused';
