use Test;

# `::("x")` looks up the symbol `x`. A variable `$x` is another one, `$x`
# (#24904).

plan 21;

{
    my $Int = 3;
    is-deeply ::('Int'), Int, 'a core type beside a variable of its name';
    my $Foo = 3;
    class Foo { }
    is-deeply ::('Foo'), Foo, 'a class beside one';
    my $name = 'Foo';
    is-deeply ::($name), Foo, '... by a name in a variable';
}

my $x = 1;
nok ::('x').defined, 'a variable alone';
is ::('$x'), 1, '... is found with its sigil';
is $::('x'), 1, '... or as $::("x")';
sub f($param) { ::('param').defined }
nok f(3), 'a parameter';
nok (1..1).map(-> $i-th { ::('i-th').defined })[0], 'a parameter of a block';
class C {
    my $v = 3;
    method m { ::('v').defined }
}
nok C.m, 'a variable of a class body';
$_ = 5;
nok ::('_').defined, 'the topic';
nok EVAL(q[::('x').defined]), 'in an EVAL';
my $type = Int;
nok ::('type') ~~ Int, 'a variable that holds a type';

our $ours = 1;
{
    nok OUR::('ours').defined, 'OUR:: and an our variable';
    is OUR::('$ours'), 1, '... with its sigil';
}

my \term = 4;
is ::('term'), 4, 'a sigilless variable';
constant const = 5;
is ::('const'), 5, 'a constant';
enum E <red green>;
is-deeply ::('red'), red, 'a key of an enum';
is-deeply ::('Less'), Less, '... of a core one';
is ::('pi'), pi, 'a core constant';
sub g { 'g' }
is ::('&g')(), 'g', 'a sub';
nok ::('g').defined, '... not without its sigil';

# vim: expandtab shiftwidth=4
