use Test;

# A transform over a `.schedule-on`'d Supply runs on the scheduler, so one that
# blocks does not hold up the thread that emits (ADR-0043 Decision 2, #9932).

my @stages =
    'map'             => -> $s, &c { $s.map(&c) },
    'grep'            => -> $s, &c { $s.grep({ c($_); True }) },
    'do'              => -> $s, &c { $s.do(&c) },
    'a chain of maps' => -> $s, &c { $s.map(* + 0).map(&c).grep(* > 1) },
    'flat, map'       => -> $s, &c { $s.flat.map(&c) },
    'unique(:as)'     => -> $s, &c { $s.unique(:as(&c)) },
    'head, map'       => -> $s, &c { $s.head(1).map(&c) },
    'merge, map'      => -> $s, &c { $s.merge(Supplier.new.Supply).map(&c) },
    'share, map'      => -> $s, &c { $s.share.map(&c) };

plan 2 * @stages + 2;

sub probe($name, &derive, $supplier) {
    my $gate = Promise.new;
    my $got = Promise.new;
    my $emitter = $*THREAD.id;
    my $runner;
    derive($supplier.Supply.schedule-on($*SCHEDULER), -> $v {
        $runner = $*THREAD.id;
        await $gate;
        $v
    }).tap({ $got.keep($_) });
    # Were the transform to run in here, nothing would ever keep the gate.
    my $emitted = start { $supplier.emit(42); $*THREAD.id };
    await Promise.anyof($emitted, Promise.in(20));
    my $free = $emitted.status ~~ Kept;
    $gate.keep;
    await Promise.anyof($got, Promise.in(20));
    ok $free, "$name: emit returns while the transform blocks";
    is $got.status ~~ Kept ?? $got.result !! 'nothing', 42, "$name: the value arrives";
}

probe(.key, .value, Supplier.new) for @stages;
probe('Supplier::Preserving', @stages[0].value, Supplier::Preserving.new);
