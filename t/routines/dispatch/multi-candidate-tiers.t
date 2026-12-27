use Test;

# The order of the candidates of a multi comes from their declared signatures
# alone (rakudo's topological sort): the call's arguments do not enter it.

# --- callsame goes through a tier in declaration order, then to the next.
{
    my @ran;
    multi order(Any $a) { @ran.push: 'any'; callsame }
    multi order(Mu $a) { @ran.push: 'mu' }
    multi order(Int $a) { @ran.push: 'int'; callsame }
    multi order(Int $a where * > 0) { @ran.push: 'where'; callsame }
    order(3);
    is @ran.join(' '), 'where int any mu', 'narrower types first, a where before a plain one';
}

{
    my @ran;
    multi unrelated(Real $a, Any $b) { @ran.push: 'real'; callsame }
    multi unrelated(Any $a, Any $b) { @ran.push: 'any'; callsame }
    multi unrelated(Any $a, Str $b where *.chars) { @ran.push: 'str'; callsame }
    unrelated(3, 'x');
    is @ran.join(' '), 'real str any', 'unrelated candidates of a tier run in declaration order';
}

# --- an optional positional the call leaves out
{
    multi shorter(Int $a, $b?) { 'optional' }
    multi shorter(Int $a) { 'plain' }
    is shorter(1), 'plain', 'a candidate without an optional positional takes the call';
    is shorter(1, 2), 'optional', 'the other one takes what only it accepts';

    my @ran;
    multi leaves-out(Int $a, $b?) { @ran.push: 'optional'; callsame }
    multi leaves-out(Int $a) { @ran.push: 'plain'; callsame }
    leaves-out(1);
    is @ran.join(' '), 'plain', 'callsame does not go to the one that yielded';

    multi two-optional(Int $a, $b?) { 2 }
    multi two-optional(Int $a, $b?, $c?) { 3 }
    throws-like { two-optional(1) }, X::Multi::Ambiguous, 'two candidates with optional positionals tie';
}

# --- is default
{
    my @ran;
    multi preferred(Int $a) { @ran.push: 'first'; callsame }
    multi preferred(Int $b) is default { @ran.push: 'default'; callsame }
    preferred(1);
    is @ran.join(' '), 'default', 'is default stands alone in its tier';
}

# --- a candidate the call cannot reach still places the others
{
    multi placed(Int $a, Mu $b) { 'two' }
    multi placed($a?, Int $b = 5, :$x = 3) { 'named' }
    multi placed(Int $a) { 'one' }
    is placed(3), 'named', 'unrelated in rank: the first declared one that binds';

    multi displaced(Int $a, Int $b) { 'two' }
    multi displaced($a?, Int $b = 5, :$x = 3) { 'named' }
    multi displaced(Int $a) { 'one' }
    is displaced(3), 'one', 'a narrower candidate of another arity puts one into a later tier';
}

# --- methods: the declaring class counts as the first positional
{
    my @ran;
    class Base {
        multi method m(Int $a) { @ran.push: 'Base Int'; callsame }
        multi method m($a) { @ran.push: 'Base Any'; callsame }
    }
    class Derived is Base {
        multi method m(Cool $a) { @ran.push: 'Derived Cool'; callsame }
    }
    throws-like { Derived.new.m(1) }, X::Multi::Ambiguous,
        'a narrower class against a narrower parameter is ambiguous';
    @ran = ();
    Derived.new.m('x');
    is @ran.join(' '), 'Derived Cool Base Any Base Any', 'the parent dispatches once more behind the child';
}

# --- a chain leaves out what the arity of the call rules out
{
    my @ran;
    class Chain {
        multi method m(Int $a, $b where * > 0) { @ran.push: 'two'; callwith(1) // 'none' }
        multi method m($n where *.so) { @ran.push: 'one'; 'one' }
    }
    is Chain.new.m(0, 4), 'none', 'callwith does not reach a candidate of another arity';
    is @ran.join(' '), 'two', '... whatever condition it has';

    class Above { multi method m($a where *.so) { 'above' } }
    class Below is Above { multi method m(Str $a, $b?) { nextsame } }
    throws-like { Below.new.m('5', Nil) }, X::Multi::NoMatch,
        'the dispatcher of the parent finds nobody for the arguments';
}

# --- roles
{
    role Repeats {
        multi method m($a) { 'first' }
        multi method m($b) { 'second' }
        multi method n($a, :$x!) { 'x' }
        multi method n($a, :$y!) { 'y' }
    }
    class Composes does Repeats { }
    is Composes.new.m(1), 'first', 'of two equal candidates of a role the first is composed';
    is Composes.new.n(1, :y), 'y', 'candidates with other named parameters both are';
    is Repeats.new.m(1), 'first', '... in a pun';
    is (1 but Repeats).m(1), 'first', '... and in a mixin';

    class Repeats-itself {
        multi method m($a) { 'first' }
        multi method m($b) { 'second' }
    }
    throws-like { Repeats-itself.new.m(1) }, X::Multi::Ambiguous, 'in a class they are ambiguous';
}

# --- a literal parameter of an only method
{
    class Literal { method m("a") { 'a' } }
    is Literal.new.m("a"), 'a', 'the value it names';
    throws-like { Literal.new.m("b") }, X::TypeCheck::Binding::Parameter, 'another value is refused';
}

# --- `samewith` starts the dispatcher of the running candidate again
{
    class Restarts {
        multi method m(Int $a) { 'int ' ~ samewith('x') }
        multi method m(Str $a) { 'str' }
    }
    class Overrides is Restarts { method m($a) { 'only ' ~ callsame } }
    class Extends is Restarts { multi method m(Str $a) { 'other' } }
    is Overrides.new.m(1), 'only int str', 'not the method a subclass put before it';
    is Extends.new.m(1), 'int str', '... nor the candidates of a subclass';
    is Restarts.new.m(1), 'int str', 'in the class itself';
}

# --- a slurpy candidate does not outrank one with an optional positional
{
    my @ran;
    multi sub s($a = 'd', $b?, :$n) { @ran.push: 1; callsame }
    multi sub s(*@a) { @ran.push: 2; callsame }
    multi sub s($a?, *@b, *%h) { @ran.push: 3 }
    s(0, 1);
    is @ran.join(' '), '1 2 3', 'both are visited';
}

done-testing;
