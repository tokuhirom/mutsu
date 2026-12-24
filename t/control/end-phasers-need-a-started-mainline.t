use Test;

# A unit's END phasers count from the start of its mainline: a program that is
# left in a CHECK, INIT, PRE or ENTER phaser runs none of its own (#23640).

plan 15;

sub out(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    $proc.err.slurp(:close);
    $out.lines.join('|')
}

is out('END say "end"; INIT { say "init"; exit }; say "main"'), 'init', 'exit in an INIT block';
is out('END say "end"; sub f { say "f"; exit }; INIT f(); say "main"'), 'f', '... and in a sub it calls';
is out('END say "end"; INIT { say "init"; die "x" }; say "main"'), 'init', 'an exception in an INIT';
is out('END say "end"; my $x = INIT { say "init"; exit; 3 }; say $x'), 'init', 'an INIT for a value';
is out('END say "end"; CHECK { say "check"; exit }; say "main"'), 'check', 'exit in a CHECK';
is out('END say "end"; ENTER { say "enter"; exit }; say "main"'), 'enter', 'exit in an ENTER';
is out('END say "end"; PRE { say "pre"; False }; say "main"'), 'pre', 'a failed PRE';
is out('END say "end"; { INIT { say "init"; exit }; END say "inner" }; say "main"'), 'init',
    'phasers of an inner block';
is out('BEGIN { EVAL q[END say "begin"] }; END say "end"; INIT { exit }'), 'begin',
    'an END installed earlier still runs';

is out('END say "end"; EVAL q[INIT { say "init"; exit }; END say "inner"]; say "main"'), 'init|end',
    'only the unit left early skips its ENDs';
is out('END say "end"; try EVAL q[INIT { die "x" }; END say "inner"]; say "main"'), 'main|end',
    '... after an exception too';

is out('END say "end"; INIT { say "init" }; ENTER { say "enter" }; say "main"; exit'),
    'init|enter|main|end', 'exit in the mainline runs them';
is out('END say "end"; INIT { say "init" }; say "main"; die "x"'), 'init|main|end',
    '... and so does an exception there';
is out('END say "end"; INIT { say "init" }; sub MAIN { say "MAIN"; exit }'), 'init|MAIN|end',
    '... and an exit in MAIN';
is out('END say "end"; EVAL q[INIT { say "init" }; say "in"; END say "inner"]; say "main"'),
    'init|in|main|inner|end', 'an EVAL that runs to its end';
