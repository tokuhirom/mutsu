use Test;

# A `Proc` whose program did not start (#24311).

plan 12;

my $missing = 'nonexistent-program-24311';
my $proc = run($missing, :out);
is $proc.exitcode, -1, 'exit code';
is $proc.signal, 254, 'the signal is the low byte of the error code';
is-deeply $proc.pid, Nil, 'no pid';
is $proc.os-error,
    "Failed to spawn process $missing: no such file or directory (error code -2)", 'os-error';
is $proc.out.slurp, '', 'an empty stream';
nok $proc, 'it is false';
throws-like { sink run($missing) }, X::Proc::Unsuccessful,
    message => /'signal: 254)' \n '(OS error = Failed to spawn process'/, 'sunk';

my $async = Proc::Async.new($missing);
try await $async.start;
isa-ok $!, X::OS, 'Proc::Async';
is $!.os-error,
    "Failed to spawn process $missing: no such file or directory (error code -2)", 'its error';

my $spawned = Proc.new;
nok $spawned.spawn($missing), 'Proc.spawn';
is $spawned.signal, 254, 'has the same signal';

is-deeply run($*EXECUTABLE.absolute, '-e', '').os-error, Str, 'no error when it started';
