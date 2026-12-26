use Test;

# A `whenever` inside a `whenever`: the order values arrive in, and when the block is done.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Supply.from-list(9) { emit $_ } } } }; say $s.list｣
        => ｢(1 2 9)
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; whenever Supply.from-list(9,8) { emit $_ }; emit 100+$_; LAST { emit "L" } } }; say $s.list｣
        => ｢(1 101 2 102 L 9 8 9 8)
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) -> $a { whenever Supply.from-list(9,8) -> $b { emit "$a$b"; if $b == 9 { whenever Supply.from-list(5) { emit "$a$b$_" } } } } }; say $s.list｣
        => ｢(19 18 29 28 195 295)
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) -> $a { emit $a; whenever Supply.from-list(9,8) -> $b { emit $b; done }  } }; say $s.list｣
        => ｢(1 2 9)
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) -> $a { emit $a; whenever Supply.from-list(9,8) -> $b { emit $b; LAST { emit "l$a" } }; LAST { emit "L" }  } }; say $s.list｣
        => ｢(1 2 L 9 8 l1 9 8 l2)
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) -> $a { emit $a; whenever Supply.from-list(9,8) -> $b { die "x" }; QUIT { default { emit "Q" } } } }; say (try $s.list) // $!.message｣
        => ｢x
  in block <unit> at -e line 1

｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Supply.from-list(9) { emit $_ } } } }; $s.tap: { print $_, " " }; say ""｣
        => ｢1 2 9 
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Supply.from-list(9) { emit $_ } } } }; react { whenever $s { print $_, " " } }; say ""｣
        => ｢1 2 9 
｣,
    ｢react { whenever Supply.from-list(1,2) { print $_, " "; whenever Supply.from-list(9) { print $_, " " } } }; say ""｣
        => ｢1 2 9 9 
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Supply.from-list(9) { emit $_ } } } }; say await $s｣
        => ｢9
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Supply.from-list(9) { emit $_ } } } }; say $s.Promise.result｣
        => ｢9
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Supply.from-list(9) { emit $_ } } } }; say $s.map(* + 1).list; say $s.Channel.list; say $s.Seq｣
        => ｢(2 3 10)
(1 2 9)
(1 2 9)
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever supply { emit 9; emit 8 } { emit $_ } } } }; say $s.list｣
        => ｢(1 2 9 8)
｣,
    ｢my $s = supply { whenever supply { emit 1; emit 2 } { emit $_; if $_ == 1 { whenever Supply.from-list(9) { emit $_ } } } }; say $s.list｣
        => ｢(1 2 9)
｣,
    ｢my $s = supply { emit 0; whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Supply.from-list(9) { emit $_ } } }; whenever Supply.from-list(5) { emit $_ }; emit 3 }; say $s.list｣
        => ｢(0 3 1 2 5 9)
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Supply.from-list(9) { emit $_; done } } }; whenever Supply.from-list(5,6) { emit $_ } }; say $s.list｣
        => ｢(1 2 5 6 9)
｣,
    ｢my $s = supply { emit 1; emit 2 }; say ($s.list, 1).raku; my @a = $s.list, 3; say @a.raku; say [$s.list].raku; say $s.list.elems; say $s.list.raku; say ($s.list,).elems; say "{$s.list}"｣
        => ｢((1, 2), 1)
[(1, 2), 3]
[1, 2]
2
(1, 2)
1
1 2
｣,
    ｢my $s = supply { emit 1; emit 2 }; my %h = a => $s.list; say %h.raku; say (a => $s.list).raku; say $s.list.^name; say ($s.list, 1).gist; say \($s.list).raku｣
        => ｢{:a($(1, 2))}
:a((1, 2))
List
((1 2) 1)
\((1, 2))
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Promise.in(.2) { emit 7 } } } }; $s.tap({say $_}, done => {say "done"}); sleep .5｣
        => ｢1
2
7
done
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Promise.in(.2) { emit 7 } } } }; my $c = $s.Channel; say $c.list｣
        => ｢(1 2 7)
｣,
    ｢my $p=Supplier.new; my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever $p { emit $_ } } } }; $s.tap({say $_}, done => {say "done"}); $p.emit(5); $p.done; sleep .1｣
        => ｢1
2
5
done
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 2 { whenever Promise.kept(7) { emit $_ } } } }; say $s.list｣
        => ｢(1 2 7)
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Promise.in(.1) { emit 7; done } } } }; say $s.list｣
        => ｢(1 2 7)
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_; whenever Promise.in(.1) { emit 7 }; done if $_ == 2 } }; $s.tap({say $_}, done => {say "done"}); sleep .3｣
        => ｢1
2
done
｣,
    ｢my $s = supply { CLOSE say "close"; whenever Supply.from-list(1,2) { emit $_; LAST say "last"; if $_ == 1 { whenever Promise.in(.1) { emit 7; LAST say "last2" } } } }; $s.tap({say $_}, done => {say "done"}); sleep .3｣
        => ｢1
2
last
7
last2
done
close
｣,
    ｢my $s = supply { CLOSE say "close"; whenever Supply.from-list(1,2) { emit $_; if $_ == 1 { whenever Promise.in(.1) { emit 7 } } } }; my $t = $s.tap({say $_}, done => {say "done"}); $t.close; sleep .3｣
        => ｢1
2
close
｣,
    ｢my $s = supply { whenever Supply.from-list(1) { whenever Supply.interval(.02) { emit $_; done if $_ == 3 } } }; say $s.list｣
        => ｢(0 1 2 3)
｣,
    ｢my $p=Supplier.new; my $s = supply { whenever Supply.from-list(1) { whenever $p { emit $_ } } }; react { whenever $s { say $_ }; whenever Promise.in(.1) { $p.emit(1); $p.done } }; say "end"｣
        => ｢1
end
｣,
    ｢my $s = supply { whenever Supply.from-list(1) { whenever Supply.from-list(2) { whenever Promise.in(.1) { emit 3 } } } }; say $s.list; say (await $s)｣
        => ｢(3)
3
｣,
    ｢my $s = supply { whenever Supply.from-list(1,2) { emit $_ } }; $s.tap({say $_}, done => {say "done"})｣
        => ｢1
2
done
｣,
    ｢my $c = Channel.new; $c.send(1); $c.close; say "x{$c.list}"｣
        => ｢x1
｣,
    ｢my $p = supply { emit 1; emit 2 }; say "{$p.Seq}"; say ($p.Seq,1).gist; say ($p.List,1).gist｣
        => ｢1 2
((1 2) 1)
((1 2) 1)
｣,
    ｢my $s = supply { emit 1; emit 2 }; say "{$s.list}"; say ~$s.list; say $s.list.join("-"); my $l=$s.list; say "$l"; say $s.list eq "1 2"; say "a" ~ $s.list｣
        => ｢1 2
1 2
1-2
1 2
True
a1 2
｣,
    ｢my $s = supply { emit 1; emit 2 }; my $l = $s.list; say ($l,1).gist; say ($s.list,1).gist; put ($s.list,1); say [$s.list,1]; say (a=>$s.list).gist; say {a=>$s.list}.gist｣
        => ｢((1 2) 1)
((1 2) 1)
1 2 1
[(1 2) 1]
a => (1 2)
{a => (1 2)}
｣,
    ｢my $l = supply { emit 1; emit 2 }.list; say $l.raku; say [$l,].raku; say $l.List.raku｣
        => ｢$(1, 2)
[(1, 2),]
(1, 2)
｣,
;

# Programs refused at compile time, with the message.
my @refused =
    ｢sub q { whenever Supply.from-list(9) { emit $_ } }; my $s = supply { whenever Supply.from-list(1,2) { emit $_; q() } }; say $s.list｣
        => ｢Cannot have a 'whenever' block outside the scope of a 'supply' or 'react' block｣,
;

plan +@rows + @refused;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}

for @refused {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    ok $proc.out.slurp(:close).contains(.value), "refused: {.key}";
}
