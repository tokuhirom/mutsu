use v6;
use Test;

# ADR-20166 (#20166): a `use lib` whose path the parse folds (roast's
# `$*PROGRAM.parent(2).add(...)`, `$?FILE.IO.parent.add(...)`) is applied when
# the parser reaches it, like a literal path, so it does not hold back a later
# `BEGIN` from running at parse time. A `BEGIN` that reads `$*REPO` after it
# still waits for the prologue, which registers the path there. Every
# expectation is what rakudo prints.

plan 3;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

{
    my %r = run-code 'use lib $*PROGRAM.add("lib"); BEGIN { say "begin" }; 1 +;';
    is %r<out>, "begin\n", 'a BEGIN after a folded use lib runs at parse time';
}

{
    my %r = run-code 'use lib $?FILE.IO.parent.add("lib"); BEGIN { say "begin" }; 1 +;';
    is %r<out>, "begin\n", 'so does one after a $?FILE path';
}

my @log;
BEGIN @log.push('begin');
is-deeply @log, ['begin'], 'the unit sees what it did';
