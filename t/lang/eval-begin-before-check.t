use Test;
use MONKEY-SEE-NO-EVAL;

plan 7;

my @events;
throws-like { EVAL q[BEGIN { @events.push('begin') }; nosuch()] },
    X::Undeclared::Symbols, 'EVAL reports the later CHECK-time error';
is-deeply @events, ['begin'], 'BEGIN runs before the CHECK-time error, once';

@events = ();
throws-like { EVAL q[my $x; BEGIN { $x = 3; @events.push($x) }; nosuch()] },
    X::Undeclared::Symbols, 'EVAL still reports an undeclared routine after BEGIN';
is-deeply @events, [3], 'BEGIN reaches its unit lexical before CHECK';

is EVAL(q[my $x; BEGIN { $x = 3 }; $x]), 3,
    'the unit lexical value reached by BEGIN is available to the unit';

@events = ();
dies-ok { EVAL q[BEGIN { @events.push('parsed') }; 1 + ] },
    'a syntax error after BEGIN is still reported';
is-deeply @events, ['parsed'], 'a partial reparse does not rerun BEGIN';
