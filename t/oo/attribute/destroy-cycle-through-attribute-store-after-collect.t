use Test;

# #19698: `$obj.attr = value` stashed a copy of the stored value under the
# caller's `!attr` / `.attr` env names even where no method body binds them,
# and the copy lived until the next store under the same name. A forced
# `gather` stored that way is a `Seq` body shared with that stash, which a
# collect in between treats as an external holder (it does not trace through a
# shared wrapper), so the object -> Seq -> object cycle looked live, left the
# candidate buffer, and was never offered again once the stash was
# overwritten. The nightly GC-stress job (`MUTSU_GC_EVERY_CANDIDATE=1024`)
# lands such a collect now and then; a collect at every candidate push lands
# one in every iteration, which lost every cycle.

plan 4;

{
    # Rakudo (which ignores the knob) and mutsu reclaim every cycle but
    # possibly the last loop iteration's.
    my $code = q:to/END/;
        my $cyclic = 0;
        class Holder { has $.g is rw; submethod DESTROY { $cyclic++ } }
        for ^100 {
            my $h = Holder.new;
            $h.g = gather { take $h; take 1 };
        }
        $*VM.request-garbage-collection;
        say $cyclic;
        END
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err,
        :env(%*ENV, MUTSU_GC_EVERY_CANDIDATE => 1);
    my $cyclic = $proc.out.slurp(:close).trim;
    $proc.err.slurp(:close);
    is $proc.exitcode, 0, 'the GC child exits cleanly';
    ok $cyclic >= 99, 'self-referencing gathers stored under a collect per candidate are reclaimed'
        or diag "reclaimed $cyclic of 100";
}

# The stash is still updated where a method body binds the attribute variable.
{
    class Counter {
        has $.cnt is rw = 0;
        method bump { self.cnt = $!cnt + 4; $!cnt }
    }
    my $c = Counter.new;
    is $c.bump, 4, 'an accessor store inside a method is seen through $!attr';
    $c.cnt = 10;
    is $c.cnt, 10, 'an accessor store outside a method still writes the attribute';
}
