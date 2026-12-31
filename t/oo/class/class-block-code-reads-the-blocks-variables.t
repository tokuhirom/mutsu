use Test;

# The code in a loop or a branch of a class body reads the variables of that
# block, not the ones of the name that the class declares.

plan 31;

class AFor { our $z = 4; for 1..2 { my $z = 14; our sub f { { $z }() } }; our sub g { $z } }
is AFor::f(), 14, 'a closure of an our sub in a for, over a package variable';
is AFor::g(), 4, '... and the package variable stays';

class AIf { my $z = 4; if 1 { my $z = 14; our sub f { $z }; our sub m { (1, 2).map({ $z }).join(' ') } }; our sub g { $z } }
is AIf::f(), 14, 'an our sub in an if, over a variable of the class';
is AIf::m(), '14 14', '... from a map';
is AIf::g(), 4, '... and the variable of the class stays';

class APointy { our $z = 4; for 1..2 { my $z = 14; our sub f { -> { $z } } } }
is APointy::f()(), 14, 'a pointy block that outlives the call';

class AList { our $z = 4; for 1..2 { my ($z, $y) = 14, 15; our sub f { { $z + $y }() } } }
is AList::f(), 29, 'variables of a list declaration';

grammar AGrammar { our $z = 4; if 1 { my $z = 14; our sub f { { $z }() } } }
is AGrammar::f(), 14, 'in a grammar';

class AParam { my $z = 4; for 1..2 -> $z { our sub f { { $z }() } }; our sub g { $z } }
is AParam::f(), 2, 'the parameter of a for';
is AParam::g(), 4, '... and the variable of the class stays';

class AGiven { my $z = 4; given 1 { my $z = 14; our sub f { { $z }() } } }
is AGiven::f(), 14, 'in a given';

class AWhen { my $z = 4; given 5 { when 5 { my $z = 14; our sub f { { $z }() } } } }
is AWhen::f(), 14, 'in a when';

class AWith { my $z = 4; with 5 { my $z = 14; our sub f { $z } } }
is AWith::f(), 14, 'in a with';

class AWhile { my $z = 4; my $i = 0; while $i++ < 1 { my $z = 14; our sub f { $z } } }
is AWhile::f(), 14, 'in a while';

class ALoop { my $z = 4; loop { my $z = 14; our sub f { $z }; last } }
is ALoop::f(), 14, 'in a loop';

class ANested { my $z = 4; { if 1 { my $z = 14; our sub f { { $z }() } } } }
is ANested::f(), 14, 'in an if of a block';

class AStep { my $z = 4; if 1 { my $z = 14; our sub f { $z++; $z } }; our sub g { $z } }
is (AStep::f(), AStep::f(), AStep::g()), (15, 16, 4), 'a step of the variable';

class AHash { my %z = a => 4; if 1 { my %z = a => 14; our sub f { %z<a> } }; our sub g { %z<a> } }
is (AHash::f(), AHash::g()), (14, 4), 'a hash';

class ATerm { my \z = 4; if 1 { my \z = 14; our sub f { z } }; our sub g { z } }
is (ATerm::f(), ATerm::g()), (14, 4), 'a sigilless variable';

class ARegex { my $z = 4; if 1 { my $z = 14; our sub f { / <{ $z }> / } } }
ok '14' ~~ ARegex::f(), 'the code of a regex';

class AMethod { our $z = 4; if 1 { my $z = 14; method f { $z }; method c { { $z }() } }; method g { $z } }
is AMethod.f, 14, 'a method in an if, over a package variable';
is AMethod.c, 14, '... from a closure';
is AMethod.g, 4, '... and a method of the class reads the package variable';

class AMethodStep { my $z = 4; if 1 { my $z = 14; method f { $z++; $z } }; method g { $z } }
is (AMethodStep.f, AMethodStep.f, AMethodStep.g), (15, 16, 4), 'a method that steps the variable';

class AMethodFor { our $z = 4; for 1..2 { my $z = 14; method f { (1, 2).map({ $z }).join(' ') } } }
is AMethodFor.f, '14 14', 'a method in a for, from a map';

class ABeside { our $z = 4; if 1 { { my $z = 14 }; method f { $z } } }
is ABeside.f, 4, 'a method beside a block that declares the variable';

class AOwn { our $z = 4; if 1 { my $z = 14; method f { my $z = 24; { $z }() } } }
is AOwn.f, 24, 'a variable of the method itself is nearer';

# Each sub that a loop makes keeps the variable of its own turn.
{
    my $loop = 'our @subs; for 1..3 -> $turn { our sub each { $turn }; @subs.push: &each }';
    is-deeply EVAL("package EvalPackage \{ $loop }; \@EvalPackage::subs».()"), [1, 2, 3],
        'a loop in a package of an EVAL';
    is-deeply EVAL("class EvalClass \{ $loop }; \@EvalClass::subs».()"), [1, 2, 3],
        'a loop in a class of an EVAL';
    is-deeply EVAL("class EvalOwn \{ my \$turn = 9; $loop; our sub own \{ \$turn } }; (\@EvalOwn::subs».(), EvalOwn::own())"),
        ([1, 2, 3], 9), 'beside a variable of the class';
}
class LoopClass {
    my $turn = 9;
    our @subs;
    for 1..3 -> $turn { our sub each { $turn }; @subs.push: &each }
    our sub own { $turn }
}
is-deeply (@LoopClass::subs».(), LoopClass::own()), ([1, 2, 3], 9), 'a loop in a class of the file';
