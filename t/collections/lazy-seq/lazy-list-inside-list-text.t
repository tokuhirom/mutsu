use Test;

# A list that holds a lazy list, a Channel's list or a Supply's list, as text.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢my $l = gather { take 1; take 2 }; say ($l, 1).raku; say ($l,1); say [$l, 1].raku｣
        => ｢($((1, 2).Seq), 1)
((1 2) 1)
[(1, 2).Seq, 1]
｣,
    ｢my $l = (1,2,3).map(* + 1); say ($l, 1).raku; say ($l, 1)｣
        => ｢($((2, 3, 4).Seq), 1)
((2 3 4) 1)
｣,
    ｢my $l = (gather { take 1; take 2 }).list; say ($l, 1).raku; say ($l, 1); say (a => $l).raku; say "$l"｣
        => ｢($(1, 2), 1)
((1 2) 1)
:a($(1, 2))
1 2
｣,
    ｢my $l = (gather { take 1; take 2 }).cache; say ($l, 1).raku; say ($l, 1)｣
        => ｢($(1, 2), 1)
((1 2) 1)
｣,
    ｢my $l = supply { emit 1; emit 2 }.list; say ($l, 1).raku; say $l[1]; say ($l, 1)｣
        => ｢($(1, 2), 1)
2
((1 2) 1)
｣,
    ｢my $c = Channel.new; $c.send(1); $c.close; say ($c.list, 1).raku; say ($c.list, 1)｣
        => ｢((1,), 1)
(() 1)
｣,
    ｢my $l = Supply.from-list(1,2).list; say ($l, 1).raku; say ($l, 1); my @a = 0, $l; say @a; say [0, |$l]｣
        => ｢($(1, 2), 1)
((1 2) 1)
[0 (1 2)]
[0 1 2]
｣,
    ｢my $s=gather {take 1;take 2}; say "{$s}"; say (gather {take 1;take 2},1).gist｣
        => ｢1 2
((1 2) 1)
｣,
    ｢my $c = Channel.new; $c.send(1); $c.close; say "x{$c.list}"｣
        => ｢x1
｣,
    ｢my $p = supply { emit 1; emit 2 }; say "{$p.Seq}"; say ($p.Seq,1).gist; say ($p.List,1).gist｣
        => ｢1 2
((1 2) 1)
((1 2) 1)
｣,
    ｢my $p = Supply.from-list(1,2); say "{$p.list}"; say ($p.list, 1); say $p.list; put $p.list; say ($p.list,1).Str; say $p.list.Str; say $p.list.gist｣
        => ｢1 2
((1 2) 1)
(1 2)
1 2
1 2 1
1 2
(1 2)
｣,
    ｢say (1,2).map({ my $c = Channel.new; $c.send($_); $c.close; $c.list })｣
        => ｢((1) (2))
｣,
    ｢say (1,2).map({ my $c = Channel.new; $c.send($_); $c.close; $c.list }).raku｣
        => ｢((1,), (2,)).Seq
｣,
    ｢say (1,2).map({ my $c = Channel.new; $c.send($_); $c.close; $c.list }).list.gist｣
        => ｢((1) (2))
｣,
    ｢my @a = (1,2).map({ my $c = Channel.new; $c.send($_); $c.close; $c.list }); say @a｣
        => ｢[(1) (2)]
｣,
    ｢say (1,2).map({ my $x = $_; (supply { emit $x }).list })｣
        => ｢((1) (2))
｣,
    ｢say "{(1,2).map({ my $x = $_; (supply { emit $x }).list })}"｣
        => ｢1 2
｣,
    ｢say (1,2).map({ my $x = $_; Supply.interval(.01).head($x).list })｣
        => ｢((0) (0 1))
｣,
    ｢say (3,).map({ Supply.from-list($_).start(* + 1).list })｣
        => ｢((Supply.new))
｣,
    ｢my @s = (3,).map({ Supply.from-list($_).start(* + 1) }); say @s.map(*.list); say @s.map({ .list }).list｣
        => ｢((Supply.new))
((Supply.new))
｣,
    ｢print (1,2).map({ my $x = $_; (supply { emit $x }).list }), "\n"｣
        => ｢1 2
｣,
    # An element whose `.gist` is a method call.
    ｢class A { method gist { "g" } }; say ((supply { emit (A.new, 1) }).list, 2)｣
        => ｢(((g 1)) 2)
｣,
    ｢class A { method gist { "g" } }; my %h = a => (supply { emit A.new }).list; say %h｣
        => ｢{a => (g)}
｣,
    ｢class A { has $.x = 3 }; my $l = (supply { emit A.new }).list; say ($l,).gist｣
        => ｢((A.new(x => 3)))
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
