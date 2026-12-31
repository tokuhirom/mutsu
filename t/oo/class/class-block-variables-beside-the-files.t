use v6;
use Test;

# The variable of a block in a class body, where the file, the class and the
# caller have one of the name too (PR 25851).

plan 15;

my $z = 100;
our $y = 200;

class AMod { module In { our sub f { $z }; my $z = 35 } }
class AModState { module In { our sub f { $z }; state $z = 36 } }
{
    my $z = 600;
    is AMod::In::f(), 35, 'a module in a class: a sub ahead of the declaration';
    is AModState::In::f(), 36, '... of a state variable';
}

class AIf { our $z = 10; if 1 { my $z = 11; method f { $z++; $z } } }
class AFor { our $z = 10; for 1 { my $z = 12; method f { $z++; $z } } }
class ALoop { our $z = 10; loop { my $z = 13; method f { $z++; $z }; last } }
class ABare { our $z = 10; { my $z = 14; method f { $z++; $z } } }
is (AIf.f, AFor.f, ALoop.f, ABare.f), (12, 13, 14, 15), 'methods of blocks, over a package variable';
is $z, 100, '... leave the variable of the file alone';
is ($AIf::z, $AFor::z, $ALoop::z, $ABare::z), (10, 10, 10, 10), '... and those of the classes';

my @z = 100;
class AArray { our @z = 10; if 1 { my @z = 11; method f { @z.push(1); @z } } }
is AArray.f, [11, 1], 'an array';
is (@z, @AArray::z), ([100], [10]), '... the other two are left alone';

class SOur { our $z = 10; if 1 { state $z = 13; our sub f { $z++; $z } } }
class SMy { my $z = 10; if 1 { state $z = 13; our sub f { $z++; $z } } }
class SFor { my $z = 10; for 1..3 { state $z = 13; $z++; our sub f { $z++; $z } } }
{
    my $z = 600;
    is (SOur::f(), SOur::f()), (14, 15), 'a state variable, over a package variable';
    is (SMy::f(), SMy::f()), (14, 15), '... over a variable of the class';
    is (SFor::f(), SFor::f()), (17, 18), '... of a loop';
}

class YIf { my $y = 20; if 6 -> $y { our sub f { $y } } }
class YOur { our $y = 20; if 7 -> $y { our sub f { $y } } }
class YMy { if 1 { my $y = 5; our sub f { $y++; $y }; method m { $y } } }
{
    my $y = 600;
    is YIf::f(), 6, 'the parameter of an if, over a package variable of the file';
    is YOur::f(), 7, '... and over one of the class';
    is YMy::f(), 6, 'a variable of a block';
    is YMy.m, 6, '... in a method';
}
is $y, 200, 'the package variable of the file is left alone';
