use v6;
use Test;

# The report of an exception that left a `BEGIN` or the initializer of a
# `constant` shows what the exception itself says of where it was thrown.

plan 14;

sub deep($x) { die "deep $x" }

sub report-of(Str $code) {
    try EVAL $code;
    my $exception = $!;
    isa-ok $exception, X::Comp::BeginTime, $code;
    $exception.gist.lines
}

my @begin = report-of 'BEGIN deep(1)';
my $details = @begin.first('Exception details:', :k);
is @begin[$details + 1], '  deep 1', 'the message of the exception';
like @begin[$details + 2], /^ '    in sub deep at '/, 'the routines it came through';

my @constant = report-of "\nconstant c1 =\n   deep(2);";
like @constant[3], /^ 'at EVAL_' \d+ ':2' $/, 'the declaration is on its own line';
$details = @constant.first('Exception details:', :k);
like @constant[$details + 1], /'===SORRY!=== Error while compiling EVAL_'/, 'a constant reports a place';
is @constant[$details + 2], '  deep 2', '... the message';
like @constant[$details + 3], /^ '  at EVAL_' \d+ ':3' $/, '... the line of the initializer';
is @constant[$details + 4], '  ------>    <HERE>deep(2);', '... and its start';

# A routine nothing declares is missed as the initializer is compiled, so
# nothing of it runs.
my $ran = 0;
sub ran { $ran++ }
for 'constant c2 = do { ran; &nosuch }', 'constant c3 = try { ran; &nosuch }',
    'constant c4 = do { ran; if 1 { &nosuch } }' -> $code {
    try EVAL $code;
    is $!.exception.message, 'Could not find a compile-time-value for lexical &nosuch', $code;
}
is $ran, 0, 'the initializers did not run';
throws-like 'constant c5 = { &nosuch }', X::Undeclared::Symbols, 'a closure is compiled later';
