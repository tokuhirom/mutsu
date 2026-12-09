use Test;

plan 3;

# A `BEGIN` that reads `$*CU` runs at parse time. The tree `$*CU` answers
# after the parse is rebuilt from the unit's source; that parse runs no
# `BEGIN` and keeps none in the BEGIN-time prologue (ADR-20166's measurement
# reads `MUTSU_TRACE=begin`, which names every kept `BEGIN`).

my $code = q:to/CODE/;
    my @log;
    BEGIN { @log.push: "first" }
    BEGIN { my $cu = $*CU; $cu.add-check-code({ @log.push: "check" }) }
    say @log.join(",");
    CODE

my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :env(%*ENV, MUTSU_TRACE => 'begin');
is $proc.out.slurp(:close), "first,check\n", 'each BEGIN ran once, the check code after them';
my $err = $proc.err.slurp(:close);
nok $err.contains('kept in the prologue'), 'no BEGIN is reported kept';
nok $err.contains('prologue effect'), 'no prologue effect is reported';

# vim: expandtab shiftwidth=4
