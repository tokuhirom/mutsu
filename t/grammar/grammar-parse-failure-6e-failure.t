use v6.e.PREVIEW;
# A failed full `.parse` of a 6.e grammar returns a Failure carrying
# X::Syntax::Confused (the 6.c/6.d form returns Nil and skips building it,
# #22602).
use Test;

grammar New { token TOP { 'a' 'b' 'c' } }

my $r = New.parse('abx');
isa-ok $r, Failure, 'a 6.e grammar returns a Failure';
isa-ok $r.exception, X::Syntax::Confused, 'carrying X::Syntax::Confused';
ok New.parse('abc'), 'a matching input still parses';

done-testing;
