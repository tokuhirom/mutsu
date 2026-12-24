use Test;

# Hyper operators over an empty array, multi-dimensional slice assignment, and a Seq as a subscript (#23504, #23508).

plan 23;

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R ([] »+» 1).raku; R (1 «+« []).raku; R (() »+« []).raku; R ([] »+« ()).raku;
    is @said.join('|'), '[]|[]|()|[]',
        'say ([] »+» 1).raku; say (1 «+« []).raku; say (() »+« []).raku; say ([] »+« ()).raku';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R ([] »+» (1,2)).raku; R ([] «+» (1,2)).raku; R ([1,2] «+» ()).raku;
    is @said.join('|'), '[]|[]|[]',
        'say ([] »+» (1,2)).raku; say ([] «+» (1,2)).raku; say ([1,2] «+» ()).raku';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my int @a; R (@a »+» 1).raku;
    is @said.join('|'), 'array[int].new()',
        'my int @a; say (@a »+» 1).raku';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a; my &f = &infix:<+>; R (@a »[&f]« []).raku;
    is @said.join('|'), '[]',
        'my @a; my &f = &infix:<+>; say (@a »[&f]« []).raku';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a; @a[0,1;0,1] = 1..4; R @a;
    is @said.join('|'), '[[1 2] [3 4]]',
        'my @a; @a[0,1;0,1] = 1..4; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a; @a[2,3;0,1,2] = 1,2; R @a;
    is @said.join('|'), '[(Any) (Any) [1 2 (Any)] [(Any) (Any) (Any)]]',
        'my @a; @a[2,3;0,1,2] = 1,2; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %h; %h{"a","b";"x","y"} = 1..4; R %h<b><y>, %h.elems;
    is @said.join('|'), '42',
        'my %h; %h{"a","b";"x","y"} = 1..4; say %h<b><y>, %h.elems';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a = [1,2],[3,4]; @a[*;1] = 8,9; R @a;
    is @said.join('|'), '[[1 8] [3 9]]',
        'my @a = [1,2],[3,4]; @a[*;1] = 8,9; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a; my $v = (1,2,3,4); @a[0,1;0,1] = $v; R @a;
    is @said.join('|'), '[[1 2] [3 4]]',
        'my @a; my $v = (1,2,3,4); @a[0,1;0,1] = $v; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a; @a[0,1;0,1] = 1..*; R @a;
    is @said.join('|'), '[[1 2] [3 4]]',
        'my @a; @a[0,1;0,1] = 1..*; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a; my $l = (0,1); @a[$l;0] = 1..4; R @a;
    is @said.join('|'), '[(Any) (Any) [1]]',
        'my @a; my $l = (0,1); @a[$l;0] = 1..4; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a = [1,2],[3,4]; @a[1,0;0,1] = @a[0,1;0,1]; R @a;
    is @said.join('|'), '[[3 4] [1 2]]',
        'my @a = [1,2],[3,4]; @a[1,0;0,1] = @a[0,1;0,1]; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a[2;2]; @a[0,1;0,1] = 1..4; R @a;
    is @said.join('|'), "[[1 2]\n [3 4]]",
        'my @a[2;2]; @a[0,1;0,1] = 1..4; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a[2;2]; @a[0;*] = 1,2; R @a;
    is @said.join('|'), "[[1 2]\n [(Any) (Any)]]",
        'my @a[2;2]; @a[0;*] = 1,2; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my Int @a[2;2]; try @a[0;0] = "a"; R $!.^name;
    is @said.join('|'), 'X::TypeCheck::Assignment',
        'my Int @a[2;2]; try @a[0;0] = "a"; say $!.^name';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $x; $x[0,1;1] = 5,6; R $x;
    is @said.join('|'), '[[(Any) 5] [(Any) 6]]',
        'my $x; $x[0,1;1] = 5,6; say $x';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %h; %h{gather { take "a"; take "b" }} = 10,11; R %h;
    is @said.join('|'), '{a => 10, b => 11}',
        'my %h; %h{gather { take "a"; take "b" }} = 10,11; say %h';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %h; my $s = <a b>.Seq; %h{$s} = 10,11; R %h.elems;
    is @said.join('|'), '1',
        'my %h; my $s = <a b>.Seq; %h{$s} = 10,11; say %h.elems';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %h; %h{<a b>.map(*.uc)} = 10,11; R %h;
    is @said.join('|'), '{A => 10, B => 11}',
        'my %h; %h{<a b>.map(*.uc)} = 10,11; say %h';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @a; @a[(0,1).map(*+1)] = 1,2; R @a;
    is @said.join('|'), '[(Any) 1 2]',
        'my @a; @a[(0,1).map(*+1)] = 1,2; say @a';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %h = ab => 1; R (%h{()} = 5).raku; R %h;
    is @said.join('|'), '()|{ab => 1}',
        'my %h = ab => 1; say (%h{()} = 5).raku; say %h';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %h = a=>1, b=>2; R %h{gather { take "a"; take "b" }}:exists; R %h{gather { take "a" }}:delete; R %h;
    is @said.join('|'), '(True True)|(1)|{b => 2}',
        'my %h = a=>1, b=>2; say %h{gather { take "a"; take "b" }}:exists; say %h{gather { take ...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %h; %h{<a b>.sort} X+= 1; R %h;
    is @said.join('|'), '{a => 1, b => 1}',
        'my %h; %h{<a b>.sort} X+= 1; say %h';
}
