use Test;

# An Array or a Hash stored through an element of a List is an item of the container there.

plan 49;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $a; my $b; my @a=1,2; sub raw(\x) is raw { x }; (raw($a), $b) = (@a,1); out $a.raku, $b.raku;
    is @out.join('~'), '$[1, 2]1', 'my $a; my $b; my @a=1,2; sub raw(\\x) is raw { x }; (raw($a), $b) = (@a,1); say $a.raku, $b.raku';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; (do { $a }, $b) = (@a,1); out $a.raku, $b.raku;
    is @out.join('~'), '$[1, 2]1', 'my $a; my $b; my @a=1,2; (do { $a }, $b) = (@a,1); say $a.raku, $b.raku';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; ($a, $b) = (@a,1); out $a.raku, $b.raku;
    is @out.join('~'), '$[1, 2]1', 'my $a; my $b; my @a=1,2; ($a, $b) = (@a,1); say $a.raku, $b.raku';
}

{
    @out = ();
    my $a; my $b; my %a=a=>2; (do { $a }, $b) = (%a,1); out $a.raku, $b.raku;
    is @out.join('~'), '${:a(2)}1', 'my $a; my $b; my %a=a=>2; (do { $a }, $b) = (%a,1); say $a.raku, $b.raku';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; (do { $a }, $b) = ((1,2),1); out $a.raku, $b.raku;
    is @out.join('~'), '$(1, 2)1', 'my $a; my $b; my @a=1,2; (do { $a }, $b) = ((1,2),1); say $a.raku, $b.raku';
}

{
    @out = ();
    my $a; my @a=1,2; raw($a) = @a; out $a.raku; sub raw(\x) is raw { x };
    is @out.join('~'), '$[1, 2]', 'my $a; my @a=1,2; raw($a) = @a; say $a.raku; sub raw(\\x) is raw { x }';
}

{
    @out = ();
    my $a; my @a=1,2; (do { $a }) = @a; out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my @a=1,2; (do { $a }) = @a; say $a.raku';
}

{
    @out = ();
    my %h; my $b; my @a=1,2; (%h<a>, $b) = (@a,1); out %h.raku;
    is @out.join('~'), '{:a($[1, 2])}', 'my %h; my $b; my @a=1,2; (%h<a>, $b) = (@a,1); say %h.raku';
}

{
    @out = ();
    my %h; my $b; my @a=1,2; sub raw(\x) is raw { x }; (raw(%h<a>), $b) = (@a,1); out %h.raku;
    is @out.join('~'), '{:a($[1, 2])}', 'my %h; my $b; my @a=1,2; sub raw(\\x) is raw { x }; (raw(%h<a>), $b) = (@a,1); say %h.raku';
}

{
    @out = ();
    my @h; my $b; my @a=1,2; sub raw(\x) is raw { x }; (raw(@h[1]), $b) = (@a,1); out @h.raku;
    is @out.join('~'), '[Any, [1, 2]]', 'my @h; my $b; my @a=1,2; sub raw(\\x) is raw { x }; (raw(@h[1]), $b) = (@a,1); say @h.raku';
}

{
    @out = ();
    my class C { has $.s is rw }; my $o = C.new; my $b; my @a=1,2; ($o.s, $b) = (@a,1); out $o.s.raku;
    is @out.join('~'), '$[1, 2]', 'my class C { has $.s is rw }; my $o = C.new; my $b; my @a=1,2; ($o.s, $b) = (@a,1); say $o.s.raku';
}

{
    @out = ();
    my class C { has $.s is rw }; my $o = C.new; my $b; my @a=1,2; (True ?? $o.s !! 1, $b) = (@a,1); out $o.s.raku;
    is @out.join('~'), '$[1, 2]', 'my class C { has $.s is rw }; my $o = C.new; my $b; my @a=1,2; (True ?? $o.s !! 1, $b) = (@a,1); say';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = @a; out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = @a; say $a.raku';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; (($a, $b)[0], $b) = (@a,1); out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my $b; my @a=1,2; (($a, $b)[0], $b) = (@a,1); say $a.raku';
}

{
    @out = ();
    my @x; my $b; my @a=1,2; (raw(@x), $b) = (@a,1); out @x.raku, $b.raku; sub raw(\x) is raw { x };
    is @out.join('~'), '[[1, 2], 1]Any', 'my @x; my $b; my @a=1,2; (raw(@x), $b) = (@a,1); say @x.raku, $b.raku; sub raw(\\x) is raw { x }';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; my $l = ($a,$b); (|$l,) = (@a,1); out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my $b; my @a=1,2; my $l = ($a,$b); (|$l,) = (@a,1); say $a.raku';
}

{
    @out = ();
    my $a; my $b; my @t := ($a, $b); @t[0] = 5; out $a.raku;
    is @out.join('~'), '5', 'my $a; my $b; my @t := ($a, $b); @t[0] = 5; say $a.raku';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = @a; out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = @a; say $a.raku';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = [1,2]; out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = [1,2]; say $a.raku';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = (1,2); out $a.raku;
    is @out.join('~'), '$(1, 2)', 'my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = (1,2); say $a.raku';
}

{
    @out = ();
    my $a; my $b; my %a=1,2; my @t := ($a, $b); @t[1] = %a; out $b.raku;
    is @out.join('~'), '${"1" => 2}', 'my $a; my $b; my %a=1,2; my @t := ($a, $b); @t[1] = %a; say $b.raku';
}

{
    @out = ();
    my $a; my @a=1,2; my $t = ($a, 1); $t[0] = @a; out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my @a=1,2; my $t = ($a, 1); $t[0] = @a; say $a.raku';
}

{
    @out = ();
    my $a; my @a=1,2; my $t = ($a, 1); my $i=0; $t[$i] = @a; out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my @a=1,2; my $t = ($a, 1); my $i=0; $t[$i] = @a; say $a.raku';
}

{
    @out = ();
    my $a; my @a=1,2; my @t := ($a, 1); my $i=0; @t[$i] = @a; out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my @a=1,2; my @t := ($a, 1); my $i=0; @t[$i] = @a; say $a.raku';
}

{
    @out = ();
    my $a; my @a=1,2; my @t := ($a, 1); @t[0,] = @a,; out $a.raku;
    is @out.join('~'), '$[1, 2]', 'my $a; my @a=1,2; my @t := ($a, 1); @t[0,] = @a,; say $a.raku';
}

{
    @out = ();
    sub f(@t) { @t[0] = [1,2] }; my $a; f(($a,1)); out $a.raku;
    is @out.join('~'), '$[1, 2]', 'sub f(@t) { @t[0] = [1,2] }; my $a; f(($a,1)); say $a.raku';
}

{
    @out = ();
    my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = @a; @a.push(3); out $a.raku; $a.push(4); out @a;
    is @out.join('~'), '$[1, 2, 3]~[1 2 3 4]', 'my $a; my $b; my @a=1,2; my @t := ($a, $b); @t[0] = @a; @a.push(3); say $a.raku; $a.push(4); say @a';
}

{
    @out = ();
    my $a; my $b; my %a=a=>2; my @t := ($a, $b); @t[0] = %a; %a<b>=3; out $a.raku;
    is @out.join('~'), '${:a(2), :b(3)}', 'my $a; my $b; my %a=a=>2; my @t := ($a, $b); @t[0] = %a; %a<b>=3; say $a.raku';
}

{
    @out = ();
    my @a=1,2; my @t := (1,2); try { @t[0] = @a }; out $!.^name, $!.message;
    is @out.join('~'), 'X::Assignment::ROCannot modify an immutable List ((1 2))', 'my @a=1,2; my @t := (1,2); try { @t[0] = @a }; say $!.^name, $!.message';
}

{
    @out = ();
    my @a=1,2; my @t := (1,2); try { @t[5] = @a }; out $!.^name, $!.message;
    is @out.join('~'), 'X::Assignment::ROCannot modify an immutable List ((1 2))', 'my @a=1,2; my @t := (1,2); try { @t[5] = @a }; say $!.^name, $!.message';
}

{
    @out = ();
    my @a=1,2; my $t = 1..3; try { $t[0] = @a }; out $!.^name, $!.message;
    is @out.join('~'), 'X::Assignment::ROCannot modify an immutable Range (1..3)', 'my @a=1,2; my $t = 1..3; try { $t[0] = @a }; say $!.^name, $!.message';
}

{
    @out = ();
    my @a=1,2; my $t = Map.new("a",1); try { $t<a> = @a }; out $!.^name, $!.message;
    is @out.join('~'), 'X::AdHocCannot change key \'a\' in an immutable Map', 'my @a=1,2; my $t = Map.new("a",1); try { $t<a> = @a }; say $!.^name, $!.message';
}

{
    @out = ();
    my @a=1,2; my $x; my $t = Map.new((a=>$x,)); try { $t<a> = @a }; out $!; out $x;
    is @out.join('~'), 'Nil~[1 2]', 'my @a=1,2; my $x; my $t = Map.new((a=>$x,)); try { $t<a> = @a }; say $!; say $x';
}

{
    @out = ();
    my @a=1,2; my Int $x; my @t := ($x,1); try { @t[0] = @a }; out $!.^name; out $x;
    is @out.join('~'), 'X::TypeCheck::Assignment~(Int)', 'my @a=1,2; my Int $x; my @t := ($x,1); try { @t[0] = @a }; say $!.^name; say $x';
}

{
    @out = ();
    my @a=1,2; my $x; my @t := ($x,1)>>.self; try { @t[0] = @a }; out $!.^name; out $x;
    is @out.join('~'), 'X::Assignment::RO~(Any)', 'my @a=1,2; my $x; my @t := ($x,1)>>.self; try { @t[0] = @a }; say $!.^name; say $x';
}

{
    @out = ();
    my @a=1,2; my $s = SetHash.new; $s<a> = @a; out $s;
    is @out.join('~'), 'SetHash(a)', 'my @a=1,2; my $s = SetHash.new; $s<a> = @a; say $s';
}

{
    @out = ();
    my @a=1,2; my %s is SetHash; %s<a> = @a; out %s;
    is @out.join('~'), 'SetHash(a)', 'my @a=1,2; my %s is SetHash; %s<a> = @a; say %s';
}

{
    @out = ();
    my @a; my %s is SetHash = <a b>; %s<a> = @a; out %s;
    is @out.join('~'), 'SetHash(b)', 'my @a; my %s is SetHash = <a b>; %s<a> = @a; say %s';
}

{
    @out = ();
    my @a=1,2; my $s = BagHash.new; $s<a> = @a; out $s;
    is @out.join('~'), 'BagHash(a(2))', 'my @a=1,2; my $s = BagHash.new; $s<a> = @a; say $s';
}

{
    @out = ();
    my @a=1,2; my %h; %h[0] = @a; out %h;
    is @out.join('~'), '{1 => 2}', 'my @a=1,2; my %h; %h[0] = @a; say %h';
}

{
    @out = ();
    my @a=1,2; my %h; %h[0] = 3,4; out %h;
    is @out.join('~'), '{3 => 4}', 'my @a=1,2; my %h; %h[0] = 3,4; say %h';
}

{
    @out = ();
    my @a=1,2; my %h; %h[0] = (3,4); out %h;
    is @out.join('~'), '{3 => 4}', 'my @a=1,2; my %h; %h[0] = (3,4); say %h';
}

{
    @out = ();
    my @a=1,2; my %h; %h[0] = [3,4]; out %h;
    is @out.join('~'), '{3 => 4}', 'my @a=1,2; my %h; %h[0] = [3,4]; say %h';
}

{
    @out = ();
    my %g=a=>1; my %h; %h[0] = %g; %g<b>=1; out %h;
    is @out.join('~'), '{a => 1}', 'my %g=a=>1; my %h; %h[0] = %g; %g<b>=1; say %h';
}

{
    @out = ();
    my %g=a=>1; my %h; %h[0] = %g.pairs; out %h;
    is @out.join('~'), '{a => 1}', 'my %g=a=>1; my %h; %h[0] = %g.pairs; say %h';
}

{
    @out = ();
    my %g=a=>1; my $h = {}; $h[0] = 5; out $h;
    is @out.join('~'), '5', 'my %g=a=>1; my $h = {}; $h[0] = 5; say $h';
}

{
    @out = ();
    my %g=a=>1; my $h = {}; $h[0] = %g; out $h;
    is @out.join('~'), '{a => 1}', 'my %g=a=>1; my $h = {}; $h[0] = %g; say $h';
}

{
    @out = ();
    my %g=a=>1; my $h = {}; $h[0] = [1,2]; out $h;
    is @out.join('~'), '[1 2]', 'my %g=a=>1; my $h = {}; $h[0] = [1,2]; say $h';
}

{
    @out = ();
    my @a=1,2; my $h = {}; $h[0] = @a; out $h;
    is @out.join('~'), '[1 2]', 'my @a=1,2; my $h = {}; $h[0] = @a; say $h';
}
