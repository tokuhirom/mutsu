use Test;

# Identity of a Blob, a Slip held in a scalar inside [...], and substr-rw on an allomorph (#23516).

plan 8;

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R Blob.new(1) === Blob.new(1); R Buf.new(1) === Buf.new(1); R blob8.new(1) === Blob.new(1); R "a".encode === "a".encode; R Blob.new(1) === Blob.new(2);
    is @said.join('|'), 'True|False|False|True|False',
        'say Blob.new(1) === Blob.new(1); say Buf.new(1) === Buf.new(1); say blob8.new(1) === Bl...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R Blob.new(1).WHICH; R blob16.new(1, 300).WHICH; R "aé".encode.WHICH; R blob8.new(65, 200).WHICH; R Blob.new.WHICH;
    is @said.join('|'), 'Blob|BF8B4530D8D246DD74AC53A13471BBA17941DFF7|Blob[uint16]|D40D5E9A41120F2C37EA6B17E71375D5CED096D3|utf8|76B955E90CD7C14CB742E739A0FC796AAF9AC01C|Blob[uint8]|639C5799AEFF5690E89DCD0BBBA9693AA65BCBFC|Blob|DA39A3EE5E6B4B0D3255BFEF95601890AFD80709',
        'say Blob.new(1).WHICH; say blob16.new(1, 300).WHICH; say "aé".encode.WHICH; say blob8.n...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R Blob.new(1).WHICH.^name; R Buf.new(1).WHICH.^name;
    is @said.join('|'), 'ValueObjAt|ObjAt',
        'say Blob.new(1).WHICH.^name; say Buf.new(1).WHICH.^name';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R (Blob.new(1), Blob.new(1), Buf.new(1), Buf.new(1)).unique.elems; R set(Blob.new(1), Blob.new(1)).elems; R Blob.new(1, 2) ∈ (Blob.new(1, 2),);
    is @said.join('|'), '3|1|True',
        'say (Blob.new(1), Blob.new(1), Buf.new(1), Buf.new(1)).unique.elems; say set(Blob.new(1...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %h{Any}; %h{Blob.new(1)} = 5; R %h{Blob.new(1)}; %h{Buf.new(1)} = 6; R %h{Buf.new(1)};
    is @said.join('|'), '5|(Any)',
        'my %h{Any}; %h{Blob.new(1)} = 5; say %h{Blob.new(1)}; %h{Buf.new(1)} = 6; say %h{Buf.ne...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $a = <-42>; $a.substr-rw(0,1) = "3"; R $a.raku; my $c = <1.5>; substr-rw($c, 0, 1) = "x"; R $c.raku;
    is @said.join('|'), '"342"|"x.5"',
        'my $a = <-42>; $a.substr-rw(0,1) = "3"; say $a.raku; my $c = <1.5>; substr-rw($c, 0, 1)...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $s = slip(1,2); R [$s].elems; R [$s].raku; my @a = [$s]; R @a.elems; my $e = Empty; R [$e].elems; R [$s,].elems; R [$s, 3].elems; R [|$s].elems;
    is @said.join('|'), '1|[slip(1, 2),]|1|1|2|3|2',
        'my $s = slip(1,2); say [$s].elems; say [$s].raku; my @a = [$s]; say @a.elems; my $e = E...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    for (slip(1,2),) -> $x { R [$x].elems }; given slip(1,2) { R [$_].elems }; for slip(1,2), 3 { R [$_].raku };
    is @said.join('|'), '1|1|2|[1]|[2]|[3]',
        'for (slip(1,2),) -> $x { say [$x].elems }; given slip(1,2) { say [$_].elems }; for slip...';
}
