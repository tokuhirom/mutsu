use Test;

# The fast compile tier (#19631: opt_level=none, single-pass register
# allocation, straight-line runs batched into one `step_run` call) must mean
# exactly what the speed tier means. The same program runs with every chunk
# in the fast tier (`MUTSU_JIT_FAST_TIER_OPS=0`) and with none in it, and the
# two outputs must agree.

plan 2;

my $program = q:to/END/;
    sub classify(\v) {
        my $out = '';
        with v {
            if $_ ~~ Int { $out = 'i' ~ ($_ * 2 + 1) }
            elsif $_ ~~ Str { $out = 's' ~ .uc ~ .chars }
            else { $out = 'o' }
        }
        else { $out = 'u' }
        $out
    }
    my @in = (1, 'ab', 2.5, Any, -3);
    my $acc = '';
    my $n = 0;
    for ^400 -> $i {
        $acc ~= classify(@in[$i % 5]);
        $n += $i % 7;
        next if $i %% 3;
        $n -= 1;
    }
    my $warned = 0;
    for ^200 { CONTROL { $warned++; .resume } ; warn 'x' if $_ == 150 }
    say $acc.chars, ' ', $acc.substr(0, 30), ' ', $n, ' ', $warned;
    END

my %fast = %*ENV, MUTSU_JIT_FAST_TIER_OPS => '0';
my %speed = %*ENV, MUTSU_JIT_FAST_TIER_OPS => '1000000';
my $f = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%fast));
my $s = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%speed));
my $fo = $f.out.slurp(:close);
my $so = $s.out.slurp(:close);
ok $fo.chars > 0 && $f.exitcode == 0, 'the program runs with every chunk in the fast tier';
is $fo, $so, 'the fast tier and the speed tier print the same';
