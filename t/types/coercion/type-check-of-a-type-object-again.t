use Test;
use nqp;

# `$type ~~ T` with a type object on the left, asked again and again at one
# site: the answer may be remembered, but only as long as it holds.

plan 15;

class Base { }
class Kid is Base { }
role Flies { }
class Bird does Flies { }

sub asked(Mu $left, Mu $right) { (^4).map({ $left ~~ $right }).unique.List }

is-deeply asked(Kid, Base), (True,), 'a subclass';
is-deeply asked(Base, Kid), (False,), 'but not the other way round';
is-deeply asked(Bird, Flies), (True,), 'a class that does the role';
is-deeply asked(Int, Real), (True,), 'a core role';
is-deeply asked(Int, Positional), (False,), 'a role the type does not do';

# The type object and an instance of one class are asked at one site.
sub definite(Mu $left) { ($left ~~ Base:D, $left ~~ Base:U, $left ~~ Base) }
is-deeply (Kid, Kid.new, Kid, Kid.new).map({ definite($_) }).List,
    ((False, True, True), (True, False, True), (False, True, True), (True, False, True)),
    'a smiley tells the type object from its instance';

# Two types of one name.
{
    my class Kid { }
    is-deeply asked(Kid, Base), (False,), 'a lexical class of the same name is another type';
}
is-deeply asked(Kid, Base), (True,), 'and the outer one answers as before';

sub captured(::T $, Mu $left) { $left ~~ T }
is-deeply (captured(Int, Int), captured(Str, Int), captured(Base, Kid), captured(Kid, Base)),
    (True, False, True, False), 'a captured type is the one of the call';

subset Even of Int where * %% 2;
is-deeply asked(Even, Int), (True,), 'a subset matches what it narrows';

# What answers may change while the program runs.
class Judge { }
is-deeply asked(Int, Judge), (False,), 'not yet';
Judge.^add_method('ACCEPTS', method (Mu $x) { $x === Int });
Judge.^compose;
is-deeply asked(Int, Judge), (True,), 'an ACCEPTS added later is called';
is-deeply asked(Str, Judge), (False,), 'for every type';

class Holder { has Int $.n; has Base $.b }
my $h = Holder.new;
is-deeply (^3).map({ (nqp::istype($h.n, Int), nqp::istype($h.b, Kid)).join }).List,
    ('10', '10', '10'), 'nqp::istype of attributes nobody set';

my @kinds = (Int, Kid, Bird, Str, Int, Kid).map: {
    when Flies { 'flies' }
    when Base { 'base' }
    when Numeric { 'number' }
    default { 'other' }
}
is @kinds.join(' '), 'number base flies other number base', 'when over type objects';
