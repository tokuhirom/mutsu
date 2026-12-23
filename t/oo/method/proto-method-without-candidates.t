use Test;

# `proto method m(|) {*}` in a class with no `multi` of the name refuses every
# call, whatever a parent or a composed role offers (#23389).

plan 13;

sub no-candidates(&code, $call, $what) {
    subtest $what => {
        plan 2;
        my $e;
        { code(); CATCH { default { $e = $_ } } }
        isa-ok $e, X::Multi::NoMatch, 'the exception';
        is $e.message, "Cannot resolve caller $call; Routine does not have any candidates.  Is only the proto defined?", 'the message';
    }
}

class Alone { proto method m(|) {*} }
no-candidates { Alone.new.m }, 'm(Alone:D)', 'an instance';
no-candidates { Alone.m(1, :a) }, 'm(Alone:U, Int:D, :a)', 'a type object, with arguments';

role OnlyR { method m { 1 } }
class BesideOnly does OnlyR { proto method m(|) {*} }
no-candidates { BesideOnly.new.m }, 'm(BesideOnly:D)', "beside a role's only method";

class ParentOnly { method m { 1 } }
class ChildOfOnly is ParentOnly { proto method m(|) {*} }
no-candidates { ChildOfOnly.new.m }, 'm(ChildOfOnly:D)', "over a parent's method";

class ParentMulti { multi method m { 1 } }
class ChildOfMulti is ParentMulti { proto method m(|) {*} }
no-candidates { ChildOfMulti.new.m }, 'm(ChildOfMulti:D)', "over a parent's multi";

class Inherits is Alone { }
no-candidates { Inherits.new.m }, 'm(Inherits:D)', 'an inherited proto';

role ProtoR { proto method m(|) {*} }
class FromRole does ProtoR { }
no-candidates { FromRole.new.m }, 'm(FromRole:D)', 'a proto from a role';

# What still finds a method.
role MultiR { multi method m { 'role multi' } }
class WithMulti does MultiR { proto method m(|) {*} }
is WithMulti.new.m, 'role multi', "a role's multi is a candidate";

class AddsMulti is Alone { multi method m { 'child multi' } }
is AddsMulti.new.m, 'child multi', "a child's multi is a candidate";

class Replaces is Alone { method m { 'child only' } }
is Replaces.new.m, 'child only', "a child's only method replaces the proto";

class OwnBody does OnlyR { proto method m(|) { 'body' } }
is OwnBody.new.m, 'body', 'a proto with a body of its own runs it';

class OnlyOverRole does ProtoR { method m { 'class only' } }
is OnlyOverRole.new.m, 'class only', "a class's method over a role's proto";

ok Alone.can('m'), 'the proto is a method the class has';
