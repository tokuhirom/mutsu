use Test;

# A Slip held by a Scalar is one element of [...]; an accessor hands out the bare Slip (#23516).

plan 2;

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    class A { has $.x; has $.y is rw; method z { [$.x].elems } }; my $o = A.new(x => slip(1,2), y => slip(1,2)); for ^3 { R [$o.x].elems; R $o.x.raku; R $o.z; R (0, $o.x).elems };
    is @said.join('|'), '2|slip(1, 2)|1|3|2|slip(1, 2)|1|3|2|slip(1, 2)|1|3',
        'class A { has $.x; has $.y is rw; method z { [$.x].elems } }; my $o = A.new(x => slip(1...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $s = slip(1,2); R [$s.raku.EVAL].elems; sub f { my $s = slip(1,2); $s }; R [f()].elems; R [$s // 1].elems; R [$s<>].elems; R [($s,)].elems; R [[$s]].elems; R [True ?? $s !! 1].elems;
    is @said.join('|'), '1|1|1|2|2|1|1',
        'my $s = slip(1,2); say [$s.raku.EVAL].elems; sub f { my $s = slip(1,2); $s }; say [f()]...';
}
