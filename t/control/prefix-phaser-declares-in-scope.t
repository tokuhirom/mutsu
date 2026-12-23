use Test;

# A phaser written without a block opens no scope: what it declares inside an
# expression belongs to the scope around it (#23217). Every expectation is
# Rakudo's.

plan 34;

{
    (BEGIN my @l).push(1);
    is-deeply @l, [1], 'BEGIN over an array declaration in an expression';
    my $y = BEGIN my $x = 5;
    is "$x $y", '5 5', 'BEGIN over an initialized scalar as an initializer';
    $x++;
    is "$x $y", '6 5', 'the initialized variable is a separate one';
    is (BEGIN my Int $typed = 3) + 1, 4, 'the value takes part in the expression';
    is $typed.VAR.of, Int, 'the declared type is kept';
    (BEGIN my ($a, @b) = 1, 2, 3);
    is "$a @b[]", '1 2 3', 'a list declaration';
    (BEGIN my constant Q = 3);
    is Q, 3, 'a constant';
    is (BEGIN sub four { 4 }).(), 4, 'the value of a routine declaration';
    is four, 4, 'a routine';
    is (BEGIN my $d is default(7)), 7, 'a default';
    $d = 1;
    $d = Nil;
    is $d, 7, 'the default stays with the variable of the scope';
    (BEGIN my $*dyn = 8);
    is $*dyn, 8, 'a dynamic variable';
}

{
    (INIT my @i).push(1);
    is-deeply @i, [1], 'INIT over a declaration';
    (CHECK my %c)<a> = 1;
    is %c<a>, 1, 'CHECK over a declaration';
    my $r = "a{BEGIN my $in-string = 5}b";
    is $r, 'a5b', 'inside a string';
    is (0 && (BEGIN my $skipped = 5)), 0, 'an expression that is not reached';
    is $skipped, 5, '... is declared and has its value';
}

(BEGIN my @unit).push(1);
is-deeply @unit, [1], 'at the top level of the unit';
my $value = INIT my $unit = 5;
is "$unit $value", '5 5', '... as an initializer';
BEGIN sub declared-in-begin { 4 }
is declared-in-begin, 4, 'a statement BEGIN over a routine';
BEGIN my $from-begin = declared-in-begin() + 1;
is $from-begin, 5, '... which a later BEGIN can call';

# The value is the static container, which every entry of the scope shares; the
# scope's own variable is cloned from it when the entry first uses it.
sub entries(&code) { (^3).map({ code() }).eager.join(' ') }

is entries({ (BEGIN my @l).push(1); @l.elems }), '1 2 3', 'an array gathers over entries';
is entries({ (INIT my @l).push(1); @l.elems }), '1 2 3', '... under INIT';
is entries({ (CHECK my %h)<a>++; +%h<a> }), '1 2 3', '... and a hash under CHECK';
is entries({ (BEGIN my $x = 5)++; $x }), '6 7 8', 'a scalar changed through the value';
is entries({ my $y = BEGIN my $x = 5; $x++; "$x$y" }), '65 65 65',
    'a scalar changed through the variable';
is entries({ my $v := (BEGIN my $x = 5); $v++; $x++; "$v$x" }), '67 78 89',
    'the variable is cloned at its first use';
is entries({ my $x = 0; if (BEGIN my $c = 5) { $c++; $x = $c }; $x }), '6 6 6',
    'a condition: the block changes its own variable';
is entries({ INIT my @l; @l.push(1); @l.elems }), '1 1 1', 'a statement INIT: a fresh array';
is entries({ CHECK my $x = 5; $x++; $x }), '6 6 6', 'a statement CHECK: a fresh scalar';
is entries({ BEGIN my $x = 5; $x++; $x }), '6 6 6', 'a statement BEGIN: a fresh scalar';

class C {
    method m { (BEGIN my @l).push(1); @l.elems }
}
is C.m ~ C.m, '12', 'in a method';

is EVAL('{ (BEGIN my @l).push(1); @l }()'), [1], 'in an EVAL';
throws-like '{ (BEGIN { my @inner }).push(1); @inner }()', X::Undeclared,
    'a phaser with a block keeps its declaration';
