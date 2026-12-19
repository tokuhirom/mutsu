# ADR-9291 D3: a statement-level `$t := $u` between two plain scalar locals
# compiles to one `BindLocalScalar` op, which seats the source's cell in the
# target slot directly when neither slot has a name-based reader, and runs
# the general bind otherwise. Every shape must print what the general bind
# prints.
#
# The fixture runs three ways: the slot bind on, `MUTSU_BIND_LOCAL_SLOT=off`
# and `MUTSU_KERNEL=off`. The shapes live in
# t/fixtures/bind-local-scalar-shapes.raku.
use Test;

plan 7;

my $fixture = $?FILE.IO.parent(3).add('fixtures/bind-local-scalar-shapes.raku').Str;
ok $fixture.IO.e, "fixture is where this test expects it ($fixture)";

sub transcript(%extra-env, *@flags) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, |@flags, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({});
my ($off-code, $off-out) = transcript({ MUTSU_BIND_LOCAL_SLOT => 'off' });
my ($kernel-code, $kernel-out) = transcript({ MUTSU_KERNEL => 'off' });

is $on-code, 0, 'the fixture runs clean with the slot bind on' or diag $on-err;
is $off-code + $kernel-code, 0, 'the fixture runs clean with each switch off';
is $on-out, $off-out, 'the slot bind agrees with the general bind';
is $on-out, $kernel-out, 'loop kernels agree with the interpreter';

is $on-out.lines.join("\n"), q:to/END/.chomp, 'the expected answers';
    outer 10000 10000
    outer 250000 249500 250000
    outer u changed
    outer 5 X::TypeCheck::Assignment
    outer Scalar True
    outer a 1
    outer 42 42 42
    outer 1000 1000
    outer 301
    outer 5 Cannot assign to an immutable value
    outer 600
    outer 301
    outer 1 P
    outer str died
    outer Int died
    outer 2
    outer 299 100 299 died
    outer 305 305 died
    outer z z
    outer 301
    END

# Not vacuous: the fixture's binds compiled to the fused op.
my $dump = transcript({}, '--dump-bytecode')[1];
ok $dump.contains('BindLocalScalar') && $dump.contains('marks_folded: true'),
    'the rebinds compile to BindLocalScalar and BindLocalValue';
