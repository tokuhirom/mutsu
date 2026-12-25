use Test;

# `start`, `migrate`, `interval`, `head`, `tail` and `skip` of a Supply work anew for each tap.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢my @s; Supply.from-list(^3).start(-> $x { say "run $x"; $x * 2 }).tap({ @s.push: $_ }); say @s.elems; say @s[0].^name; for @s { say .list }; for @s { say .list }｣
        => ｢3
Supply
run 0
(0)
run 1
(2)
run 2
(4)
run 0
(0)
run 1
(2)
run 2
(4)
｣,
    ｢say (await Supply.from-list(1,2).start({ $_ + 1 }).list)｣
        => ｢(2 3)
｣,
    ｢my $n = 0; my @s = Supply.from-list(1,2,3).start({ $n++ }).list; sleep .2; say $n｣
        => ｢0
｣,
    ｢my @s; react { whenever Supply.from-list(1,2,3).start({ $_ * 2 }) { whenever $_ { @s.push: $_ } } }; say @s.sort｣
        => ｢(2 4 6)
｣,
    ｢my @s; react { whenever (supply { emit 1; emit 2 }).start({ $_ * 2 }) { whenever $_ { @s.push: $_ } } }; say @s.sort｣
        => ｢(2 4)
｣,
    # The source is done long before the blocks are: it must not end the inner `whenever`s.
    ｢my @s; react { whenever (supply { emit 1; emit 2 }).start({ sleep .05 * $_; $_ * 2 }) { whenever $_ { @s.push: $_ } } }; say @s｣
        => ｢[2 4]
｣,
    ｢my @s; react { whenever (supply { emit 1; emit 2 }).start({ sleep .05 * $_; $_ * 2 }) { LAST @s.push("L"); whenever $_ { @s.push: $_; LAST @s.push("l") } } }; say @s｣
        => ｢[L 2 l 4 l]
｣,
    ｢say Supply.from-list(1,2,3).head(*).list; say Supply.from-list(1,2,3).tail(*).list｣
        => ｢(1 2 3)
(1 2 3)
｣,
    ｢say Supply.from-list(1,2,3).head(Inf).list; say Supply.from-list(1,2,3).tail(Inf).list｣
        => ｢(1 2 3)
(1 2 3)
｣,
    ｢say Supply.from-list(1,2,3).head(*-1).list; say Supply.from-list(1,2,3).tail(*-1).list｣
        => ｢(1 2)
(2 3)
｣,
    ｢say Supply.from-list(1,2,3).head(*-5).list; say Supply.from-list(1,2,3).tail(*-5).list｣
        => ｢()
()
｣,
    ｢my $s = Supplier.new; my @r; $s.Supply.head(*-1).tap({ @r.push($_) }); $s.emit($_) for 1..3; $s.done; say @r｣
        => ｢[1 2]
｣,
    ｢my $s = Supplier.new; my @r; $s.Supply.tail(*-1).tap({ @r.push($_) }); $s.emit($_) for 1..3; $s.done; say @r｣
        => ｢[2 3]
｣,
    ｢my $s = Supplier.new; my @r; $s.Supply.head(*).tap({ @r.push($_) }); $s.emit($_) for 1..3; $s.done; say @r｣
        => ｢[1 2 3]
｣,
    ｢my $s = Supplier.new; my @r; $s.Supply.tail(*).tap({ @r.push($_) }); $s.emit($_) for 1..3; $s.done; say @r｣
        => ｢[1 2 3]
｣,
    ｢my $s = Supplier.new; my @r; $s.Supply.tail(Inf).tap({ @r.push($_) }); $s.emit($_) for 1..3; $s.done; say @r｣
        => ｢[1 2 3]
｣,
    ｢say Supply.from-list(()).tail(1).list; say Supply.from-list(()).tail.list; say Supply.from-list(()).tail(2).list｣
        => ｢((Any))
((Any))
()
｣,
    ｢my @r; (supply { emit $_ for 1..3 }).tail(*-1).tap({ @r.push($_) }); say @r｣
        => ｢[2 3]
｣,
    ｢my @r; (supply { emit $_ for 1..3 }).head(*-1).tap({ @r.push($_) }); say @r｣
        => ｢[1 2]
｣,
    ｢say (supply { emit $_ for 1..3 }).skip(1).list; say (supply { emit $_ for 1..3 }).skip.list; say (supply { emit $_ for 1..3 }).skip(5).list｣
        => ｢(2 3)
(2 3)
()
｣,
    ｢say (supply { emit $_ for 1..5 }).rotor(2).list; say (supply { emit $_ for 1..5 }).rotor(2, :partial).list｣
        => ｢([1 2] [3 4])
([1 2] [3 4] [5])
｣,
    ｢say (supply { emit $_ for 3,1,5 }).min.list; say (supply { emit $_ for 3,1,5 }).max.list;say (supply { emit $_ for 3,1,5 }).minmax.list｣
        => ｢(3 1)
(3 5)
(3..3 1..3 1..5)
｣,
    ｢my @r; Supply.interval(.01).skip(2).head(2).tap({ @r.push: $_ }); sleep .3; say @r｣
        => ｢[2 3]
｣,
    ｢my @r; Supply.interval(.01).head(3).skip(1).tap({ @r.push: $_ }); sleep .3; say @r｣
        => ｢[1 2]
｣,
    ｢my @r; Supply.interval(.01).head(4).head(*-1).tap({ @r.push: $_ }); sleep .3; say @r｣
        => ｢[0 1 2]
｣,
    ｢my @r; Supply.interval(.01).head(4).tail(*-1).tap({ @r.push: $_ }); sleep .3; say @r｣
        => ｢[1 2 3]
｣,
    ｢say Supply.from-list(1,2).skip(-1).list; say Supply.from-list(1..5).skip(2).list｣
        => ｢(1 2)
(3 4 5)
｣,
    ｢say Supply.from-list(1..5).tail(-{ $_ + 2 }) ; CATCH { default { say .^name } }｣
        => ｢X::Multi::NoMatch
｣,
    ｢say Supply.from-list(1..5).head({ -2 }).list; say Supply.from-list(1..5).tail({ -2 }).list｣
        => ｢(1 2 3)
(3 4 5)
｣,
    ｢say Supply.from-list(1..5).head(-> $n { $n - 2 }).list｣
        => ｢(1 2 3)
｣,
    ｢my $s = Supply.from-list(1..5); say $s.head(*) === $s, $s.tail(Inf) === $s, $s.head(*-0) === $s｣
        => ｢TrueTrueTrue
｣,
    ｢say Supply.from-list(1).start(* + 1).migrate.list｣
        => ｢(2)
｣,
    ｢my $s = Supplier.new; my @r; $s.Supply.migrate.tap({ @r.push: $_ }, done => { say "done" }); $s.emit(Supply.from-list(1,2)); $s.emit(Supply.from-list(3)); $s.done; say @r｣
        => ｢done
[1 2 3]
｣,
    ｢my $s = Supplier.new; my @r; my $a = Supplier.new; my $b = Supplier.new; $s.Supply.migrate.tap({ @r.push: $_ }, done => { say "done" }); $s.emit($a.Supply); $a.emit(1); $s.emit($b.Supply); $a.emit(2); $b.emit(3); $s.done; $b.emit(4); $b.done; $a.done; say @r｣
        => ｢[1 3 4]
｣,
    ｢my @r; my $p = Promise.new; Supply.from-list(Supply.on-demand({ my $e = $_; start { sleep .05; $e.emit(5); $e.done } })).migrate.tap({ @r.push: $_ }, done => { $p.keep }); await $p; say @r｣
        => ｢[5]
｣,
    ｢say (supply { emit (supply { emit 1; emit 2 }); emit (supply { emit 3 }) }).migrate.list｣
        => ｢(1 2 3)
｣,
    ｢say (supply { emit 3 }).migrate.list｣
        => ｢.migrate needs Supplies to be emitted
  in block <unit> at -e line 1

｣,
    ｢my @r; react { whenever Supply.from-list(1).start({ sleep .05; $_ + 1 }).migrate { @r.push: $_ } }; say @r｣
        => ｢[2]
｣,
    ｢my $s = Supply.interval(.01); my @a; my $t = $s.tap({ @a.push: $_ }); sleep .035; $t.close; my @b; my $u = $s.tap({ @b.push: $_ }); sleep .035; $u.close; say @a[0], @b[0]｣
        => ｢00
｣,
    ｢my $s = Supply.interval(.01).head(2); say $s.list; say $s.list｣
        => ｢(0 1)
(0 1)
｣,
    ｢my $s = Supply.interval(.01); say $s.head(2).list; say $s.head(2).list｣
        => ｢(0 1)
(0 1)
｣,
    ｢my $s = Supply.interval(.01).map(* + 1).head(2); say $s.list; say $s.list｣
        => ｢(1 2)
(1 2)
｣,
    ｢my $s = Supply.interval(.01); my @a; my @b; my $t = $s.tap({ @a.push: $_ }); my $u = $s.tap({ @b.push: $_ }); sleep .1; .close for $t, $u; say @a[^3]; say @b[^3]｣
        => ｢(0 1 2)
(0 1 2)
｣,
    ｢my $s = Supply.interval(.01); my @a; react { whenever $s { @a.push: "a$_"; done if $_ == 2 }; whenever $s { @a.push: "b$_" } }; say @a.sort.head(4)｣
        => ｢(a0 a1 a2 b0)
｣,
    ｢my $s = Supply.interval(.01); for ^2 { my @a; react { whenever $s { @a.push: $_; done if $_ == 2 } }; say @a }｣
        => ｢[0 1 2]
[0 1 2]
｣,
    ｢my $s = Supply.interval(.01); say $s.list.head(2); say $s.list.head(2)｣
        => ｢(0 1)
(0 1)
｣,
    ｢my $s = Supply.interval(.01); say $s.Channel.receive; say $s.Channel.receive｣
        => ｢0
0
｣,
    ｢my $s = Supply.interval(.01); my $c = $s.Channel; say $c.receive; say $c.receive; my $d = $s.Channel; say $d.receive｣
        => ｢0
1
0
｣,
    ｢my $c = Supply.interval(.01).head(2).Channel; say $c.receive; say $c.receive; say (try $c.receive) // "closed"｣
        => ｢0
1
closed
｣,
    ｢say Supply.interval(.01).Channel.receive｣
        => ｢0
｣,
    ｢my $c = Supply.from-list(1,2).Channel; say $c.list｣
        => ｢(1 2)
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
