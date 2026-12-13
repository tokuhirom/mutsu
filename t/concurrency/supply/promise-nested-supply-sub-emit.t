use Test;

# `Supply.Promise` (and `await $supply`) on a supply whose `whenever` is
# driven over a nested `supply { }` source: the body's emits reach the outer
# supply, also when they are made by a sub the body calls (issue #21752,
# found in TAP::Harness).

plan 7;

{
    my $runs = 0;
    my $s = supply {
        sub forward($x) { emit $x }
        whenever supply { emit "a" } -> $l {
            die "whenever body re-entered" if ++$runs > 1;
            forward("got $l");
        }
    };
    is await($s.Promise), "got a", 'emit in a sub the body calls reaches the outer supply';
    is $runs, 1, 'the whenever body runs once per source value';
}

{
    my $s = supply { whenever supply { emit "a" } -> $l { emit "got $l" } };
    is await($s.Promise), "got a", 'a direct emit in the body keeps the promise';
    is await($s), "got a", 'await on the supply sees the same value';
}

{
    my $s = supply {
        sub forward($x) { emit $x }
        whenever supply { emit "a"; emit "b"; emit "c" } -> $l {
            forward($l.uc);
        }
    };
    is await($s.Promise), "C", 'the promise is kept with the last of several values';
}

{
    my class P { method parse($x) { "P:$x" } }
    my class C is P { method parse(|c) { nextwith(|c) } }
    my $o = C.new;
    my $s = supply {
        sub forward($x) { emit $x }
        whenever supply { emit "a" } -> $l {
            forward($o.parse($l));
        }
    };
    is await($s.Promise), "P:a", 'a nextwith-dispatched method in the forwarded value';
}

{
    my @seen;
    my $s = supply {
        sub forward($x) { emit $x }
        whenever supply { emit "a"; emit "b" } -> $l { forward("got $l") }
    };
    $s.tap: { @seen.push: $_ };
    is-deeply @seen, ["got a", "got b"], 'tap sees the same values';
}
