use Test;

# A constant and a sigilless name are declared behind their value, so a comment
# ahead of them documents what the value declares first (#25098).

plan 14;

#| block of a constant
constant c1 = { 1 };
is c1.WHY, 'block of a constant', 'a block as the value of a constant';

#| sub of a constant
constant c2 = sub { 1 };
is c2.WHY, 'sub of a constant', 'a sub';

constant c3 = #| inside
    sub { 1 };
is c3.WHY, 'inside', 'a comment inside the declaration';

#| of a term
my \t1 = { 1 };
is t1.WHY, 'of a term', 'a block as the value of a sigilless name';

#| of a class
my \t2 = class Documented { };
is Documented.WHY, 'of a class', 'a class there';

#| of a variable
my $v = { 1 };
nok $v.WHY.defined && $v.WHY eq 'of a variable', 'a variable takes the comment itself';

# The parameters of anonymous code are told apart by the line of the code.
my $f = -> #| first
    $x { 1 };
my $g = -> $x { 2 };
is $f.signature.params[0].WHY, 'first', 'a parameter of a pointy block';
nok $g.signature.params[0].WHY.defined, 'not one of the same name in another block';

my $h = sub ($x, #= of x
    $y) { 1 };
is $h.signature.params[0].WHY, 'of x', 'a parameter of an anonymous sub';
nok $h.signature.params[1].WHY.defined, 'the next one has none';

my $m = method ($x, #= of x too
    $y) { 1 };
is $m.signature.params[1].WHY, 'of x too', 'a parameter of an anonymous method';

class A {
    #| in a class
    constant c4 = { 1 };
}
is A::c4.WHY, 'in a class', 'a constant in a class';

is $=pod.grep({ .?WHEREFORE ~~ Block && .contents.join eq 'of a term' }).elems, 1,
    'the block is what the Pod is about';
is $=pod.grep(*.contents.join eq 'block of a constant').elems, 1, 'and the comment is listed once';
