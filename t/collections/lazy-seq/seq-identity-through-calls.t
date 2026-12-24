use Test;

# A Seq that a call hands back is === to the Seq a scalar holds (#23553).

plan 5;

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $t = (1,2,3).Seq; R $t.self === $t; my $r = $t.self; R $r === $t; R $t.self =:= $t; R $t.Seq === $t; R $t.item === $t; R $t<> === $t; R $t.WHICH eq $t.self.WHICH;
    is @said.join('|'), 'True|True|False|True|True|True|True',
        'my $t = (1,2,3).Seq; say $t.self === $t; my $r = $t.self; say $r === $t; say $t.self =:...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $a = (1,2).Seq; my $b = (1,2).Seq; R $a === $b; R $a.self === $b.self; R ($a, $a.self, $b).unique.elems;
    is @said.join('|'), 'False|False|2',
        'my $a = (1,2).Seq; my $b = (1,2).Seq; say $a === $b; say $a.self === $b.self; say ($a, ...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $t = (1,2,3).map(* + 1); R $t.self === $t; my $l = lazy gather { take 1; take 2 }; R $l.self === $l; class A { has $.s }; R A.new(s => $t).s === $t;
    is @said.join('|'), 'True|True|True',
        'my $t = (1,2,3).map(* + 1); say $t.self === $t; my $l = lazy gather { take 1; take 2 };...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $t = (1,2,3).Seq; my $c = $t.cache; R $c === $t.cache; R $c === $t; R $c.WHICH eq $t.WHICH; R $c.WHICH.Str.starts-with("List|");
    is @said.join('|'), 'True|False|False|True',
        'my $t = (1,2,3).Seq; my $c = $t.cache; say $c === $t.cache; say $c === $t; say $c.WHICH...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $t = (1,2,3).Seq; my $old = cas($t, $t.self, 5); R $t; my @a = (1,2).Seq,; R @a[0].self === @a[0];
    is @said.join('|'), '5|True',
        'my $t = (1,2,3).Seq; my $old = cas($t, $t.self, 5); say $t; my @a = (1,2).Seq,; say @a[...';
}
