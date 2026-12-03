use Test;

# #20013: `X::Undeclared::Symbols` builds its message as one line per report,
# each ending in a newline, so `.message` ends with one and the gist (the
# `===SORRY!===` heading followed by the message) does too. The uncaught report
# is unchanged. Expectations are rakudo 2026.11's.

plan 6;

try EVAL q[foo()];
is $!.message, "Undeclared routine:\n    foo used at line 1\n", 'one undeclared routine';
ok $!.gist.ends-with("foo used at line 1\n"), '... and its gist';

try EVAL q[foo(); zzyzx()];
ok $!.message.starts-with("Undeclared routines:\n"), 'several undeclared routines';
ok $!.message.ends-with("\n"), '... end with a newline too';
is $!.message.lines.elems, 3, '... one line per report';

my $p = run $*EXECUTABLE, '-e', "say 1;\nnosuch();", :out, :err;
my $err = $p.err.slurp(:close);
$p.out.slurp(:close);
is $err, "===SORRY!=== Error while compiling -e\nUndeclared routine:\n    nosuch used at line 2. Did you mean 'cosech'?\n\n",
    'the uncaught report is unchanged';
