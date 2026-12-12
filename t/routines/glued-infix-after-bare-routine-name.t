use Test;

# A listop name with an operator glued to it (no whitespace) is a bare call,
# and the operator is infix: rakudo's listop arguments need whitespace first.
# From Method::Modifiers: `{ '<chars>'~callsame~'</chars>' }`.

plan 6;

is "a"~join~"b", 'ab', 'join~"b" is infix ~';

class C { method m() { 'x' } }
class D is C { method m() { '<'~callsame~'>' } }
is D.new.m, '<x>', 'callsame~">" is infix ~';

class E is C { method m() { '['~nextsame~']' } }
is E.new.m, 'x', 'nextsame leaves the method before the infix runs';

my $w = C.^find_method('m').wrap(method { '{'~callsame~'}' });
is C.new.m, '{x}', 'a wrapper using callsame~"}"';
$w.restore;

sub f(|) is raw { 5 }
is "a"~f~"b", 'a5b', 'a user sub was already a bare call';
is (join ~"b"), '', 'with whitespace before it the operator is a prefix on the argument (join with separator b)';
