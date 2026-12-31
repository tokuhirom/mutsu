use Test;

# `where .meth` on a parameter smartmatches the argument against the answer,
# as any clause that is no block does (#25880).

plan 27;

sub refused(&call) { !defined try call() }

sub chars-of($x where .chars) { 'ok' }
ok refused({ chars-of('a') }), "'a' is not 1";
is chars-of(''), 'ok', "'' is 0";
is chars-of('1'), 'ok', "'1' is 1";
throws-like { chars-of('a') }, X::TypeCheck::Binding::Parameter, 'the error';

sub upper($x where .uc) { 'ok' }
ok refused({ upper('a') }), "'a' is not 'A'";
is upper('A'), 'ok', "'A' is 'A'";

sub whole($x where .Int) { 'ok' }
is whole(0), 'ok', '0 is its .Int';
ok refused({ whole(5.5) }), '5.5 is not';

sub with-topic($x where $_.abs) { 'ok' }
ok refused({ with-topic(-1) }), '$_.abs of -1';
is with-topic(1), 'ok', '$_.abs of 1';

sub named(:$x where .chars) { 'ok' }
ok refused({ named(x => 'a') }), 'a named parameter';
is named(x => ''), 'ok', '... that accepts';

sub list(@x where .elems) { 'ok' }
is list([]), 'ok', 'an empty array is 0';
is list([1, 2]), 'ok', 'an array of two is 2';

sub unpacked([$x where .chars]) { 'ok' }
ok refused({ unpacked(['a']) }), 'a parameter of a sub-signature';
is unpacked(['']), 'ok', '... that accepts';

class C { method m($x where .chars) { 'ok' } }
ok refused({ C.m('a') }), 'a method';
is C.m(''), 'ok', '... that accepts';

my &pointy = -> $x where .chars { 'ok' };
ok refused({ pointy('a') }), 'a pointy block';
is pointy(''), 'ok', '... that accepts';

multi pick(Str $x where .uc) { 'first' }
multi pick(Str $x) { 'second' }
is pick('a'), 'second', 'a multi candidate';
is pick('A'), 'first', '... that accepts';

sub block($x where { .chars }) { 'ok' }
is block('a'), 'ok', 'a block is asked for its truth';
ok refused({ block('') }), '... which is False for 0';

sub bool($x where .contains('a')) { 'ok' }
is bool('a'), 'ok', 'a method that answers a Bool';
ok refused({ bool('b') }), '... False';

sub regex($x where .match(/a/)) { 'ok' }
is regex('ab'), 'ok', 'a Match accepts everything';
