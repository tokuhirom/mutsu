use Test;

plan 3;

# A statement-form `BEGIN` in a regex code block runs at parse time, once,
# as on rakudo: in a regex that never runs, in a routine, in a grammar token
# and in a regex the parser reads twice while it backtracks over the
# expression around it (#20166). None is kept in the BEGIN-time prologue,
# which `MUTSU_TRACE=begin` would name. The output was checked against rakudo.

my $code = q:to/CODE/;
    my @log;
    if False { 'a' ~~ / a { BEGIN @log.push('regex') } / }
    sub rx { 'b' ~~ / b { BEGIN @log.push('in-sub') } / }
    grammar G { token TOP { c { BEGIN @log.push('token') } } }
    my $cmp = 'd' ~~ / d { BEGIN @log.push('cmp') } / && 1 < 2;
    BEGIN @log.push('top');
    say @log.join(',');
    CODE

my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :env(%*ENV, MUTSU_TRACE => 'begin');
is $proc.out.slurp(:close), "regex,in-sub,token,cmp,top\n", 'each BEGIN ran once, in source order';
my $err = $proc.err.slurp(:close);
nok $err.contains('kept in the prologue'), 'no BEGIN is reported kept';
nok $err.contains('prologue effect'), 'no prologue effect is reported';

# vim: expandtab shiftwidth=4
