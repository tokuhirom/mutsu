use Test;

# #21006: several Seq handles can share one reification core -- `.cache` /
# `.List` views, and since the lazy `xx` repetition every repetition of an
# existing gather (`$seq xx 2`). Each handle traced the core's edges on its
# own, so a collect saw every edge once per handle: a phantom edge that
# underflowed trial deletion ("trial-deletion strong-count underflow" under
# MUTSU_GC_VERIFY) in the program-end collect of the nightly GC-stress job.

plan 6;

sub run-child(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err,
        :env(%*ENV, MUTSU_GC => 'on', MUTSU_GC_VERIFY => 1,
            MUTSU_GC_EVERY_CANDIDATE => 1);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

{
    my ($exit, $out, $err) = run-child(q:to/END/);
        my $source = gather { take 1; take 2 };
        my @shared = $source xx 2;
        say @shared[0][0], @shared[1][1], $source[1];
        END
    is $exit, 0, 'repeating an existing gather survives a verified collect'
        or diag $err;
    is $out.trim, '122', 'the repetitions still read the shared producer';
}

{
    my ($exit, $out, $err) = run-child(q:to/END/);
        my $source = gather { take 3; take 4 };
        my $a = $source.cache;
        my $b = $source.List;
        $*VM.request-garbage-collection;
        say $a[1], $b[0];
        END
    is $exit, 0, 'two List views over one gather survive a verified collect'
        or diag $err;
    is $out.trim, '43', 'both views read the shared cache';
}

{
    my ($exit, $out, $err) = run-child(q:to/END/);
        my $n = 0;
        for ^50 {
            my $source = gather { take $_; take $_ + 1 };
            my @r = $source xx 3;
            $n += @r[2][1];
        }
        $*VM.request-garbage-collection;
        say $n;
        END
    is $exit, 0, 'shared Seq cores dropped across iterations collect cleanly'
        or diag $err;
    is $out.trim, '1275', 'every iteration read its own repetitions';
}
