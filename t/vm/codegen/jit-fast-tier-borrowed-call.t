use Test;

# The fast compile tier batches runs of straight-line ops into one `step_run`
# call (#19631). The receiver `GetLocal` of a borrowable method call
# (ADR-19599 D1) is not straight-line: its interpreter arm may run the whole
# call shape and continue after the `CallMethodMut`. Batched, the call ran
# there and then again from the emitted code, on the call's own result:
# `No such method 'id' for invocant of type 'Int'` (App::Moneymoor's
# t/11-budget-rollover.rakutest, t/15-invariants-property.rakutest and
# t/22-target-derivation.rakutest).

plan 4;

my $program = q:to/END/;
    class C { has $.id; has $.name }
    sub tally(@cs) {
        my $sum = 0;
        for @cs {
            my $c = $_;
            my $x = 1;
            my $y = 2;
            $sum += $c.id;
        }
        $sum
    }
    my @cs = (^5).map({ C.new(id => $_, name => "n$_") });
    my $t = 0;
    $t += tally(@cs) for ^300;
    say $t;
    END

my %fast = %*ENV, MUTSU_JIT_FAST_TIER_OPS => '0';
my %speed = %*ENV, MUTSU_JIT_FAST_TIER_OPS => '1000000';
my $f = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%fast));
my $s = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%speed));
my $fo = $f.out.slurp(:close);
my $fe = $f.err.slurp(:close);
my $so = $s.out.slurp(:close);
$s.err.slurp(:close);
is $f.exitcode, 0, 'a borrowed accessor call runs in the fast tier';
is $fe, '', 'without an error';
is $fo, "3000\n", 'the accessor is called once per iteration';
is $fo, $so, 'the fast tier and the speed tier print the same';
