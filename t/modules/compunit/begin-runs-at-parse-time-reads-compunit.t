use v6;
use Test;

# ADR-20166 (#20242): a top-level `BEGIN` of the program that reads `$*CU` or
# `$*R` runs at parse time. As on rakudo, `$*CU` is then the compunit being
# built: its statement list is empty at BEGIN time, and the same object holds
# the unit's statements once the parse ends. Every expectation is what rakudo
# prints.

plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes it only if it ran at
# parse time.
for (
    'BEGIN { say $*CU.^name }; 1 +;', "RakuAST::CompUnit\n", 'a BEGIN reading $*CU',
    'BEGIN { say $*R.^name }; 1 +;', "RakuAST::Resolver::Compile\n", 'a BEGIN reading $*R',
    'BEGIN { say 1 ~~ RakuAST::Var::Lexical }; 1 +;', "False\n", 'a BEGIN naming a RakuAST type',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what runs at parse time";
}

my $at-begin;
BEGIN { $at-begin = $*CU.statement-list.statements.elems }
is $at-begin, 0, 'at BEGIN time the compunit has no statements yet';

my $at-check;
CHECK { $at-check = $*CU.statement-list.statements.elems }
ok $at-check > 0, 'at CHECK time it has the unit\'s statements';

# The `$*CU` a BEGIN kept is the one the parse fills.
my @seen;
BEGIN {
    my $cu = $*CU;
    $cu.add-check-code({ @seen.push: $cu.statement-list.statements.elems });
}
ok @seen[0] > 0, 'a kept $*CU holds the statements in a check closure';

my ($first, $second);
BEGIN { $first = $*CU.WHICH }
CHECK { $second = $*CU.WHICH }
is $first, $second, 'BEGIN and CHECK see the same compunit';

my $static-name;
BEGIN { $static-name = $*CU.^name }
is $static-name, 'RakuAST::CompUnit', 'the unit sees what the BEGIN read';
