use Test;

# ADR-21132 D2: junction autothreading, Failure handling and Nil absorption
# run as one set of protocol steps before a method is chosen, so every way of
# reaching a method -- an inline receiver (`CallMethod`), a named variable
# (`CallMethodMut`), a hyper call and an internal dispatch -- agrees.

plan 25;

class C { has $.v; method twice { $!v * 2 }; method add($n) { $!v + $n } }

# Junction invocant.
{
    my $j = C.new(v => 1) | C.new(v => 2);
    is $j.twice.raku, any(2, 4).raku, 'junction invocant, named variable';
    is (C.new(v => 1) | C.new(v => 2)).twice.raku, any(2, 4).raku,
        'junction invocant, inline receiver';
    my $name = 'twice';
    is $j."$name"().raku, any(2, 4).raku, 'junction invocant, quoted name';
    is ($j,).map(*.twice).head.raku, any(2, 4).raku,
        'junction invocant, through a callable';
}

# Junction argument.
{
    my $c = C.new(v => 10);
    is $c.add(1 | 2).raku, any(11, 12).raku, 'junction argument, named variable';
    is C.new(v => 10).add(1 | 2).raku, any(11, 12).raku,
        'junction argument, inline receiver';
    my @a;
    @a.push(1 | 2);
    is @a.elems, 1, 'push takes a junction argument whole';
    my $n = 5;
    ok so($n.can(any('abs', 'nosuch'))), 'can threads a junction name (named variable)';
    ok so(5.can(any('abs', 'nosuch'))), 'can threads a junction name (inline receiver)';
}

# Failure.
{
    sub f { fail 'oops' }
    my $f = f;
    ok $f.handled.not, 'an unhandled Failure answers .handled (named variable)';
    nok f().handled, 'an unhandled Failure answers .handled (inline receiver)';
    throws-like { my $g = f; $g.chars }, X::AdHoc, message => 'oops',
        'an unhandled Failure explodes on another method (named variable)';
    throws-like { f().chars }, X::AdHoc, message => 'oops',
        'an unhandled Failure explodes on another method (inline receiver)';
    throws-like { my $g = f; $g.say(1) }, X::Multi::NoMatch,
        '.say(arg) on a Failure is X::Multi::NoMatch (named variable)';
    throws-like { f().say(1) }, X::Multi::NoMatch,
        '.say(arg) on a Failure is X::Multi::NoMatch (inline receiver)';
    throws-like { my $g = f; $g.?nosuch }, X::AdHoc, message => 'oops',
        '.? on an unhandled Failure explodes it (named variable)';
    throws-like { f().?nosuch }, X::AdHoc, message => 'oops',
        '.? on an unhandled Failure explodes it (inline receiver)';
}

# Nil.
{
    my $n := Nil;
    is-deeply Nil.nosuch, Nil, 'Nil absorbs an unknown method (inline receiver)';
    is-deeply $n.nosuch, Nil, 'Nil absorbs an unknown method (named variable)';
    is-deeply (Nil,)».nosuch, (Nil,), 'Nil absorbs an unknown method (hyper)';
    is Nil.gist, 'Nil', "Nil's own method (inline receiver)";
    is $n.gist, 'Nil', "Nil's own method (named variable)";
    is-deeply (Nil,)».gist, ('Nil',), "Nil's own method (hyper)";
    my @warned;
    {
        is-deeply (Nil,)».Num, (0e0,), 'a Cool coercion on Nil resumes with zero (hyper)';
        CONTROL { when CX::Warn { @warned.push(.message); .resume } }
    }
    is @warned, ['Use of Nil in numeric context'], 'and warns';
}
