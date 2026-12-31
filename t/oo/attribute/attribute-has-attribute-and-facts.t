use Test;
use NativeCall;

# `.^has_attribute` and what an Attribute tells about itself (#25600).

plan 15;

class C { has $.a; has @.b; has int $!c }
class D is C { has $.d }

is C.^has_attribute('$!a'), 1, 'a scalar attribute';
is C.^has_attribute('@!b'), 1, 'an array attribute';
is C.^has_attribute('$!c'), 1, 'a private native attribute';
is C.^has_attribute('$!z'), 0, 'no such attribute';
is C.^has_attribute('a'), 0, 'the name needs its twigil';
is D.^has_attribute('$!a'), 0, 'an inherited attribute is not listed';
is D.new.^has_attribute('$!d'), 1, 'on an instance';
role R { has $.z }
dies-ok { R.^has_attribute('$!z') }, 'a role has no such method';

my $a = C.^attributes[0];
ok $a.original === $a, 'original';
is $a.inlined, 0, 'inlined';
is $a.box_target, 0, 'box_target';
is $a.positional_delegate, 0, 'positional_delegate';
is $a.associative_delegate, 0, 'associative_delegate';

class P is repr('CStruct') { has int32 $.x }
class S is repr('CStruct') { HAS P $.in; has P $.out }
is S.^attributes.map(*.inlined).join(','), '1,0', 'an inlined struct';

class B { has $.q; has int $.v is box_target }
is B.^attributes.map(*.box_target).join(','), '0,1', 'a box target';
