use Test;

# A role's body runs when the composing class specializes it, at the class's
# closing brace: after the class body's custom attribute traits, and with
# each trait run exactly once (#21526). Expected answers are rakudo 2026.11's.
# Each case is an EVAL, so its compile-time effects land in @log at run time.

plan 4;

our @log;
multi sub trait_mod:<is>(Attribute $a, :$ord!) is export { @log.push: "trait $ord" }

EVAL q:to/END/;
    role NamesClass { @log.push: "body for {$?CLASS.^name}" }
    class C does NamesClass { has $.x is ord(1) }
    END
is-deeply @log, ['trait 1', 'body for C'],
    'a body naming $?CLASS runs after the trait, which runs once';

@log = ();
EVAL q:to/END/;
    role Plain { @log.push: 'plain body' }
    class D does Plain { has $.y is ord(2) }
    END
is-deeply @log, ['trait 2', 'plain body'],
    'a body that does not name the class runs after the trait too';

@log = ();
EVAL q:to/END/;
    role First  { @log.push: 'first' }
    role Second { @log.push: 'second' }
    class E does First does Second { has $.z is ord(3) }
    END
is-deeply @log, ['trait 3', 'second', 'first'],
    'several roles run their bodies last-named first, after the trait';

# The body still sees the class's own attributes with their traits applied.
@log = ();
EVAL q:to/END/;
    multi sub trait_mod:<is>(Attribute $a, :$tagged!) { $a.set_build(-> | { 7 }) }
    role Looks { @log.push: ::?CLASS.^attributes.map(*.name).join(',') }
    class F does Looks { has $.a is tagged; has $.b }
    END
is-deeply @log, ['$!a,$!b'], 'the body sees the class attributes';
