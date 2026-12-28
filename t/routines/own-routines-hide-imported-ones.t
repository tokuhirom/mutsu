use Test;
use lib 't/lib';
use ImportHidingRoutines;

# A routine or type of a class, a grammar or a block hides an imported one of
# its name for the code written in it, an `EVAL` and a regex block included.

is tick, 'imported', 'the imported routine at the top level';

{
    my @seen;
    class Statements {
        sub tick { 'own' }
        @seen.push: tick;
        @seen.push: tick();
        if 1 { @seen.push: tick }
        has $.a = tick;
        method m { tick }
        method closure { my &c = { tick }; c() }
        method mapped { (1, 2).map({ tick }).join(' ') }
        method default($x = tick) { $x }
        method evaluated { EVAL 'tick' }
        method again { EVAL 'tick() ~ tick' }
        class Inner { method m { tick } }
    }
    is @seen.join(' '), 'own own own', 'statements of the class body';
    is Statements.new.a, 'own', 'the default of an attribute';
    is Statements.m, 'own', 'a method';
    is Statements.closure, 'own', 'a closure in a method';
    is Statements.mapped, 'own own', 'a block that .map runs';
    is Statements.default, 'own', 'the default of a parameter';
    is Statements.evaluated, 'own', 'an EVAL in a method';
    is Statements.again, 'ownown', 'calls in an expression of an EVAL';
    is Statements::Inner.m, 'own', 'a nested class';
}

{
    role Ticking { sub tick { 'own' }; method m { tick } }
    is Ticking.m, 'own', 'a method of a role';
}

{
    my $seen = '';
    grammar Ticks {
        sub tick { 'own' }
        sub pick-one($x) { 'own' }
        token TOP { a { $seen ~= tick; $seen ~= ' ' ~ pick-one(1) } <?{ tick() eq 'own' }> }
    }
    ok Ticks.parse('a'), 'an assertion of a token';
    is $seen, 'own own', 'a block of a token';
}

{
    sub tick { 'own' }
    my $seen;
    my $rx = rx/a { $seen = tick }/;
    'a' ~~ $rx;
    is $seen, 'own', 'a block of a regex in a block';
    is EVAL('tick'), 'own', 'an EVAL in a block';
    sub nested { sub tick { 'nested' }; EVAL 'tick' }
    is nested, 'nested', 'an EVAL in a sub';
}

{
    sub outer { sub tick { 'own' }; { use ImportHidingRoutines; EVAL 'tick' } }
    is outer, 'imported', 'a nearer import hides the routine from an EVAL';
}

{
    class Plain { sub pick-one($x) { 'own' }; method m { pick-one(1) } }
    is Plain.m, 'own', 'a plain sub hides an imported multi';
    class Extending {
        multi sub pick-one(Rat $x) { 'own' }
        method m { (pick-one(1.5), pick-one(1), pick-one('a')).join(', ') }
    }
    is Extending.m, 'own, imported Int, imported Str', 'a multi extends the imported family';
    is pick-one(1), 'imported Int', 'the family outside the class';
}

{
    multi sub local-family(Int $x) { 'outer' }
    class Around { sub local-family($x) { 'own' }; method m { local-family(1) } }
    is Around.m, 'own', 'a plain sub hides the multi of an enclosing scope';
}

is tick, 'imported', 'the imported routine is unchanged';
{
    my class ImportHidingThing { method z { 'own' } }
    is ImportHidingThing.z, 'own', 'a my class hides an imported one';
}
is ImportHidingThing.area, 'imported', 'which is back after the block';

done-testing;
