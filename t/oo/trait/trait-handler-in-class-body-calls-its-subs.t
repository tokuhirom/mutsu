use Test;
use lib 't/lib';
use ClassBodyTraitHandler;

# A trait handler of a class body sees the routines the body declared so far,
# and an imported one all of its unit's (#23120).

plan 14;

class M {
    our @log;
    multi sub trait_mod:<is>(Attribute $a, :$spec!) { set-spec($a, $spec) }
    my sub set-spec(Attribute $a, $value) { @log.push: "{$a.name}=$value" }
    has $.x is spec(3);
    class Inner { has $.y is spec(4) }
}
ok M.new(x => 1).x == 1, 'the class composes';
ok '$!x=3' (elem) @M::log, 'an attribute trait of the class';
ok '$!y=4' (elem) @M::log, 'an attribute trait of a nested class';

my constant HANDLER = 'multi sub trait_mod:<is>(%s $r, :$foo!) { h() }; ';
for 'my sub h', 'sub h', 'our sub h', 'multi sub h' -> $decl {
    lives-ok { EVAL "class :: \{ {HANDLER.sprintf('Attribute')} $decl \{ 1 }; has \$.a is foo }; 1" },
        "`$decl` declared before the attribute";
}
for Sub => 'sub a is foo { }', Method => 'method a is foo { }' {
    my $handler = HANDLER.sprintf(.key);
    lives-ok { EVAL "class N{.key} \{ $handler sub h \{ 1 }; {.value} }; 1" },
        "a {.key} trait, the routine declared before it";
    throws-like "class L{.key} \{ $handler {.value}; sub h \{ 1 } }", X::Undeclared::Symbols,
        "a {.key} trait, the routine declared after it";
}
throws-like "class LA \{ {HANDLER.sprintf('Attribute')} has \$.a is foo; sub h \{ 1 } }",
    X::Undeclared::Symbols, 'an attribute trait, the routine declared after it';

sub listed($a, :$b) is listed { }
my sub mine($c) is listed { }
sub names { 'the program\'s own' }
is-deeply ClassBodyTraitHandler::seen().List, ('$a,$b', '$c'), 'an imported handler of a `unit class`';
is names(), 'the program\'s own', 'its unit\'s routines are not the program\'s';
