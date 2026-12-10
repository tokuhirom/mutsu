use Test;

# ADR-20414 (#20166): a top-level `BEGIN` of a string EVAL that reads `$*CU`
# runs while the EVAL's code is parsed, as the program's does (#20242). Its
# `$*CU` is the EVAL unit being built, and the check code it queues runs at the
# EVAL's CHECK phase, even when the EVAL has no CHECK phaser and no other
# BEGIN. A check code queued that way by the program's own parse runs too.
# Every expectation is what rakudo prints.

plan 7;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after the BEGIN: its output precedes it only if it ran at
# parse time.
my $out = run-code q:to/CODE/;
    try EVAL q|BEGIN { say $*CU.^name }; say 'never'; 1 +;|;
    say $!.^name;
    CODE
is $out, "RakuAST::CompUnit\nX::Comp::AdHoc\n", 'an EVAL BEGIN reading $*CU runs at parse time';

my @log;
EVAL q|BEGIN { $*CU.add-check-code({ @log.push('check') }) }; @log.push('main');|;
is-deeply @log, ['check', 'main'], 'the check code an EVAL BEGIN queues runs before the mainline';

my $at-begin;
my $at-check;
EVAL q|BEGIN { my $cu = $*CU; $at-begin = $cu.statement-list.statements.elems; $cu.add-check-code({ $at-check = $cu.statement-list.statements.elems }) }; 1; 2;|;
is $at-begin, 0, 'at BEGIN time the EVAL unit has no statements yet';
is $at-check, 3, 'the $*CU the BEGIN kept holds the EVAL unit\'s statements at CHECK time';

is run-code(q|BEGIN { $*CU.add-check-code({ say 'check' }) }; say 'main';|),
    "check\nmain\n", 'the program: check code a parse-time BEGIN queued runs with no CHECK phaser';

is run-code(q|BEGIN { $*CU.add-check-code({ say 'a' }); $*CU.add-check-code({ say 'b' }) }; say 'main';|),
    "b\na\nmain\n", 'the program: the last queued runs first';

is run-code(q|EVAL q[BEGIN { $*CU.add-check-code({ say 'check' }) }; say 'main';]|),
    "check\nmain\n", 'a string EVAL alone in the program';
