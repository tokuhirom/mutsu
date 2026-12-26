use Test;

# What the routines, modules and nested programs of an `EVAL` see of the
# variables around the call (#24254).

plan 15;

sub nested($x) { EVAL 'EVAL q[$x]' }
is nested(3), 3, 'an `EVAL` in an `EVAL` sees the variables of the first caller';

sub in-sub($x) { EVAL 'sub g { $x }; g' }
is in-sub(3), 3, 'a sub of the program';

sub in-module($x) { EVAL 'my module Mod { our sub g { $x } }; Mod::g()' }
is in-module(3), 3, 'a sub of a module of the program';

sub in-start($x) { await start { EVAL 'sub g { $x }; g' } }
is in-start(3), 3, 'a program in a `start` block';

sub sigilless(\x) { EVAL 'sub g { x }; g() + x' }
is sigilless(3), 6, 'a sigilless parameter of the caller';

sub term(\x) { my &f = { my class x { }; x.^name }; f() ~ x }
is term(3), 'x3', "a block's `my class` hides a sigilless name";

constant y = 3;
{
    my enum Keys <y z>;
    is y.^name, 'Keys', "a block's enum key hides a constant";
}
is y, 3, '... until the block ends';

sub key(\k) { { my enum Ks <k l>; is k.^name, 'Ks', 'a key hides a sigilless parameter' }; k }
is key(3), 3, '... until the block ends';

is EVAL('my $v = 5; sub g { $v }; g'), 5, "a program's own variable";
my $v = 1;
is EVAL('my $v = 5; sub g { $v }; g'), 5, "... hides the caller's";
is $v, 1, '... which keeps its value';
is EVAL('my $w = 5; my module Own { our sub g { $w } }; Own::g()'), 5,
    "a module's sub reads the program's variable";
sub counter { my $n = 0; EVAL 'sub up { $n++ }; up; up'; $n }
is counter(), 2, "a program's sub writes the caller's variable";
