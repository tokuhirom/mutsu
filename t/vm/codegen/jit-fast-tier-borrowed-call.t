use Test;

# The fast compile tier batches runs of straight-line ops into one `step_run`
# call (#19631). The receiver `GetLocal` of a borrowable method call
# (ADR-19599 D1) is not straight-line: its interpreter arm may run the whole
# call shape and continue after the `CallMethodMut`. Batched, the call ran
# there and then again from the emitted code, on the call's own result:
# `No such method 'id' for invocant of type 'Int'` (App::Moneymoor's
# t/11-budget-rollover.rakutest, t/15-invariants-property.rakutest and
# t/22-target-derivation.rakutest; also EEL's t/43-window-anchors.t and
# Timezones::ZoneInfo's t/02-roundtrip.t, #19673 / #19674).

plan 5;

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

# The same shape with no `for` loop and no `$_`, in the default tier choice:
# a routine of at least 128 ops compiles in the fast tier without any env var.
my $tz = q:to/END/;
    class Time { has int16 $.hour is rw; has int16 $.minute is rw; }
    sub normalize(Time $t) {
        {
            my int16 ($a, $b, $c) = $t.hour, $t.minute, 60;
            my int16 $d = ($b >= 0) ?? ($b div $c) !! (-1 - (-1 - $b) div $c);
            $t.minute -= $d * $c;
            if ($a >= 0 ?? ($d > 32767 - $a) !! ($d < -32768 - $a)) { return 1 } else { $t.hour += $d }
        }
        0
    }
    my $ok = 0;
    for ^300 { my $t = Time.new(:hour(25), :minute(70)); normalize($t); $ok++ if $t.hour == 26 && $t.minute == 10 }
    say $ok;
    END
my $z = run($*EXECUTABLE, '-e', $tz, :out, :err);
my $zo = $z.out.slurp(:close);
$z.err.slurp(:close);
is $zo, "300\n", 'a borrowed accessor read in a large routine runs once per call';
