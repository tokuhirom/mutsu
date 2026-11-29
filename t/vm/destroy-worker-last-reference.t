use Test;

# An instance whose last reference is dropped on a worker thread still runs
# its DESTROY (#19546). The worker may drop it after its body has finished --
# its interpreter's frames on the way out, a `start` promise's handles at the
# task boundary -- when no interpreter is left on that thread to run the
# queued DESTROY. Those used to be thrown away; they now run at the next drain
# point of any interpreter, and a requested collection first waits for a
# finished task's teardown.
#
# rakudo runs finalizers lazily at a later collection of the thread that owns
# the object, so its counts here depend on GC timing; mutsu runs a DESTROY at
# refcount death.

plan 4;

sub churn() {
    for ^4 { my @junk = (^5000).map({ [$_] }); $*VM.request-garbage-collection }
}

my $count = 0;
class Tracked { has $.n; submethod DESTROY { $count++ } }

{
    $count = 0;
    my $t = Thread.start({ my @x = (^25).map({ Tracked.new(n => $_) }); 42 });
    $t.finish;
    churn();
    is $count, 25, 'instances that die with a Thread body run their DESTROY';
}

{
    $count = 0;
    await start { my @x = (^25).map({ Tracked.new(n => $_) }); 42 };
    churn();
    is $count, 25, 'instances that die with a start body run their DESTROY';
}

{
    $count = 0;
    my $p = start { my $keep = (^25).map({ Tracked.new(n => $_) }).Array; Nil };
    await $p;
    $p = Nil;
    churn();
    is $count, 25, 'instances held by a finished start body run their DESTROY';
}

# The awaiter drops the result while the worker may still hold the promise's
# last handles: every round must count every instance (it used to lose one
# worker's whole batch now and then).
{
    my @counts;
    for ^20 {
        $count = 0;
        my @t = (^4).map: -> $w {
            start { (^25).map({ Tracked.new(n => $w * 100 + $_) }).Array }
        };
        my @objs = (await @t).map(*.Slip);
        @objs = (); @t = ();
        churn();
        @counts.push: $count;
    }
    is @counts.grep(* != 100).elems, 0, 'every round of four start batches runs all 100 DESTROYs'
        or diag @counts.join(' ');
}
