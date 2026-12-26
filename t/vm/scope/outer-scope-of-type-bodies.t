use Test;

# The body of a class or a role is a scope: `OUTER::` in a method, an attribute
# default, a statement or a sub of the body counts it, whether or not it
# declares the variable.

plan 27;

my $x = 1;
my @a = 1;

class Plain { method m { my $x = 2; $OUTER::OUTER::x } }
is Plain.m, 1, 'a body without variables counts';

class Own {
    my $x = 3;
    has $.near = $OUTER::x;
    has $.far  = $OUTER::OUTER::x;
    our $statement = $OUTER::x;
    our $block = do { $OUTER::x };
    method near-hidden { my $x = 2; $OUTER::x }
    method far-hidden  { my $x = 2; $OUTER::OUTER::x }
    method near        { $OUTER::x }
    method far         { $OUTER::OUTER::x }
    method in-block    { { $OUTER::OUTER::x } }
    method nested      { my $x = 5; { my $x = 6; $OUTER::x ~ $OUTER::OUTER::x ~ $OUTER::OUTER::OUTER::x } }
    method unit        { my $x = 6; OUTER::<$x> ~ UNIT::<$x> ~ $UNIT::x ~ OUTERS::<$x> }
    method in-map      { my $x = 6; (1..2).map({ $OUTER::OUTER::x }).join }
    method in-default($y = $OUTER::OUTER::x) { $y }
    our sub routine    { my $x = 6; $OUTER::x ~ $OUTER::OUTER::x }
}
is Own.near-hidden, 3, 'the body variable past the method\'s own';
is Own.far-hidden, 1, 'the file\'s variable past both';
is Own.near, 3, 'the body variable';
is Own.far, 1, 'the file\'s variable past the body\'s';
is Own.in-block, 3, 'from a block of the method';
is Own.nested, '531', 'from a block with its own variables';
is Own.unit, "3113", 'UNIT:: is the file';
is Own.in-map, '33', 'from the block of a .map';
is Own.in-default, 3, 'from a parameter default';
is Own::routine, '31', 'from a sub of the body';
is Own.new.near, 3, 'an attribute default: the body variable';
is Own.new.far, 1, 'an attribute default: the file\'s variable';
is $Own::statement, 1, 'a statement of the body';
is $Own::block, 3, 'a block of the body';

class Writes {
    my $x = 3;
    my @a = 5;
    method step      { my $x = 9; $OUTER::x++; $OUTER::x }
    method assign    { $OUTER::OUTER::x = 7; $x }
    method push      { my @a = 6; @OUTER::a.push(3); @OUTER::OUTER::a.push(4); @a.join }
    method elements  { @a.join }
}
is Writes.step, 4, 'a step of the body variable';
is Writes.step, 5, 'the next call sees it';
is Writes.assign, 5, 'a store past the body leaves its variable alone';
is $x, 7, 'and reaches the file\'s';
is Writes.push, '6', 'a push past the method\'s array';
is Writes.elements ~ '|' ~ @a.join, '53|14', 'reaches the body\'s and the file\'s';

sub makes($x) { my class Local { method m { my $x = 4; $OUTER::OUTER::x } }; Local.m }
is makes(3) ~ makes(5), '35', 'a class of a sub sees the sub\'s parameter';

class Around {
    my $x = 3;
    class Inside { my $x = 4; method m { my $x = 2; $OUTER::x ~ $OUTER::OUTER::x } }
}
is Around::Inside.m, '43', 'a class in a class body';

role Shared { my $x = 3; method m { my $x = 2; $OUTER::x ~ $OUTER::OUTER::x } }
class Composes does Shared { my $x = 9 }
is Composes.m, '37', 'a role method sees the role\'s body';

role Bare { method m { my $x = 2; $OUTER::OUTER::x } }
is Bare.m, 7, 'a role body without variables counts';

{
    my $x = 2;
    class InBlock { my $x = 8; method m { $x }; method outer { $OUTER::x } }
    is InBlock.m, 8, 'a body variable that hides a block\'s and the file\'s';
    is InBlock.outer, 8, 'and through OUTER::';
}
