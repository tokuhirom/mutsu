use Test;

# The value of a hyper assignment is its left side, and a lazy list hands on the
# element containers of its source (#25518).

plan 102;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @a=1,2,3; @a.lazy[1]--; out @a;
    is @out.join('~'), '[1 1 3]', 'my @a=1,2,3; @a.lazy[1]--; say @a';
}

{
    @out = ();
    my @a=1,2,3; (lazy @a)[0]++; out @a;
    is @out.join('~'), '[2 2 3]', 'my @a=1,2,3; (lazy @a)[0]++; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b = @a.lazy; $b[0]++; out @a;
    is @out.join('~'), '[2 2 3]', 'my @a=1,2,3; my $b = @a.lazy; $b[0]++; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b := @a.lazy; $b[0] = 9; out @a;
    is @out.join('~'), '[9 2 3]', 'my @a=1,2,3; my $b := @a.lazy; $b[0] = 9; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.lazy[1] = 5; out @a;
    is @out.join('~'), '[1 5 3]', 'my @a=1,2,3; @a.lazy[1] = 5; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.lazy.map({ $_++ }).eager; out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; @a.lazy.map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my @a=1,2,3; for @a.lazy { $_++ }; out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; for @a.lazy { $_++ }; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.lazy.list[1] = 5; out @a;
    is @out.join('~'), '[1 5 3]', 'my @a=1,2,3; @a.lazy.list[1] = 5; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.Seq[1] = 5; out @a;
    is @out.join('~'), '[1 5 3]', 'my @a=1,2,3; @a.Seq[1] = 5; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.Seq.lazy[1] = 5; out @a;
    is @out.join('~'), '[1 5 3]', 'my @a=1,2,3; @a.Seq.lazy[1] = 5; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $r := @a.lazy[1]; $r = 5; out @a;
    is @out.join('~'), '[1 5 3]', 'my @a=1,2,3; my $r := @a.lazy[1]; $r = 5; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.lazy[0,1] = 5,6; out @a;
    is @out.join('~'), '[5 6 3]', 'my @a=1,2,3; @a.lazy[0,1] = 5,6; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.lazy[1] += 5; out @a;
    is @out.join('~'), '[1 7 3]', 'my @a=1,2,3; @a.lazy[1] += 5; say @a';
}

{
    @out = ();
    my @a=1,2,3; sub f($x is rw) { $x = 8 }; f(@a.lazy[1]); out @a;
    is @out.join('~'), '[1 8 3]', 'my @a=1,2,3; sub f($x is rw) { $x = 8 }; f(@a.lazy[1]); say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.lazy.head = 5; out @a;
    is @out.join('~'), '[5 2 3]', 'my @a=1,2,3; @a.lazy.head = 5; say @a';
}

{
    @out = ();
    my @a=1,2,3; out (lazy @a).is-lazy; out @a.lazy[1];
    is @out.join('~'), 'True~2', 'my @a=1,2,3; say (lazy @a).is-lazy; say @a.lazy[1]';
}

{
    @out = ();
    my @a=1,2,3; (@a »+=» 1)[0] = 7; out @a;
    is @out.join('~'), '[7 3 4]', 'my @a=1,2,3; (@a »+=» 1)[0] = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $r = (@a »+=» 1); $r[0] = 7; out @a;
    is @out.join('~'), '[7 3 4]', 'my @a=1,2,3; my $r = (@a »+=» 1); $r[0] = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $r := (@a »+=» 1); $r[0] = 7; out @a;
    is @out.join('~'), '[7 3 4]', 'my @a=1,2,3; my $r := (@a »+=» 1); $r[0] = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; (@a »+=» 1)[0]++; out @a;
    is @out.join('~'), '[3 3 4]', 'my @a=1,2,3; (@a »+=» 1)[0]++; say @a';
}

{
    @out = ();
    my @a=1,2,3; for (@a »+=» 1) { $_ = 0 }; out @a;
    is @out.join('~'), '[0 0 0]', 'my @a=1,2,3; for (@a »+=» 1) { $_ = 0 }; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b = (lazy gather { take-rw $_ for @a }); $b[1]++; $b[0] = 5; out @a;
    is @out.join('~'), '[5 3 3]', 'my @a=1,2,3; my $b = (lazy gather { take-rw $_ for @a }); $b[1]++; $b[0] = 5; say @a';
}

{
    @out = ();
    my $b = (1..Inf).lazy; try { $b[0]++ }; out $!.^name;
    is @out.join('~'), 'X::Multi::NoMatch', 'my $b = (1..Inf).lazy; try { $b[0]++ }; say $!.^name';
}

{
    @out = ();
    my $b = (1,2,3).lazy; try { $b[0]++ }; out $!.^name; try { $b.head = 1 }; out $!.^name;
    is @out.join('~'), 'X::Multi::NoMatch~X::Assignment::RO', 'my $b = (1,2,3).lazy; try { $b[0]++ }; say $!.^name; try { $b.head = 1 }; say $!.^name';
}

{
    @out = ();
    my @a=1,2,3; my $b = @a.lazy; out $b[0]++, ++$b[0], $b[0]--, --$b[1]; out @a;
    is @out.join('~'), '1331~[2 1 3]', 'my @a=1,2,3; my $b = @a.lazy; say $b[0]++, ++$b[0], $b[0]--, --$b[1]; say @a';
}

{
    @out = ();
    my Int @a=1,2,3; my $b = @a.lazy; try { $b[0] = "x" }; out $!.^name; $b[7]++ if 0; try { $b[7]++ }; out $!.^name; out @a;
    is @out.join('~'), 'X::TypeCheck::Assignment~X::Multi::NoMatch~[1 2 3]', 'my Int @a=1,2,3; my $b = @a.lazy; try { $b[0] = "x" }; say $!.^name; $b[7]++ if 0; try { $b[7]++ }; ';
}

{
    @out = ();
    my @a; @a[2]=1; my $b = @a.lazy; $b[0]++; out @a;
    is @out.join('~'), '[1 (Any) 1]', 'my @a; @a[2]=1; my $b = @a.lazy; $b[0]++; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b = @a.lazy; $b[0,1]>>++; out @a;
    is @out.join('~'), '[2 3 3]', 'my @a=1,2,3; my $b = @a.lazy; $b[0,1]>>++; say @a';
}

{
    @out = ();
    my @a=1,2,3; (@a »+=» 1).map({ $_++ }); out @a;
    is @out.join('~'), '[3 4 5]', 'my @a=1,2,3; (@a »+=» 1).map({ $_++ }); say @a';
}

{
    @out = ();
    my @a=1,2,3; (@a »*=» (1,2,3))[2] = 7; out @a;
    is @out.join('~'), '[1 4 7]', 'my @a=1,2,3; (@a »*=» (1,2,3))[2] = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; my @r = (@a »+=» 1); @r[0] = 7; out @a, @r;
    is @out.join('~'), '[2 3 4][7 3 4]', 'my @a=1,2,3; my @r = (@a »+=» 1); @r[0] = 7; say @a, @r';
}

{
    @out = ();
    my @a=1,2,3; out (@a »+=» 1).^name; out @a »+=» 1;
    is @out.join('~'), 'Array~[3 4 5]', 'my @a=1,2,3; say (@a »+=» 1).^name; say @a »+=» 1';
}

{
    @out = ();
    my %h=a=>1,b=>2; out (%h »+=» 1).^name; (%h »+=» 1)<a> = 7; out %h;
    is @out.join('~'), 'Hash~{a => 7, b => 4}', 'my %h=a=>1,b=>2; say (%h »+=» 1).^name; (%h »+=» 1)<a> = 7; say %h';
}

{
    @out = ();
    my %h=a=>1,b=>2; my $r := (%h »+=» 1); $r<a>++; out %h;
    is @out.join('~'), '{a => 3, b => 3}', 'my %h=a=>1,b=>2; my $r := (%h »+=» 1); $r<a>++; say %h';
}

{
    @out = ();
    my ($a,$b)=1,2; (($a,$b) »+=» 1)[0] = 7; out $a, $b;
    is @out.join('~'), '73', 'my ($a,$b)=1,2; (($a,$b) »+=» 1)[0] = 7; say $a, $b';
}

{
    @out = ();
    my ($a,$b)=1,2; for (($a,$b) »+=» 1) { $_++ }; out $a, $b;
    is @out.join('~'), '34', 'my ($a,$b)=1,2; for (($a,$b) »+=» 1) { $_++ }; say $a, $b';
}

{
    @out = ();
    my @a=1,2,3; (@a[0,1] »+=» 1)[0] = 7; out @a;
    is @out.join('~'), '[7 3 3]', 'my @a=1,2,3; (@a[0,1] »+=» 1)[0] = 7; say @a';
}

{
    @out = ();
    my @a=[1,2],[3]; (@a »+=» 1)[0][1] = 7; out @a;
    is @out.join('~'), '[[2 7] [4]]', 'my @a=[1,2],[3]; (@a »+=» 1)[0][1] = 7; say @a';
}

{
    @out = ();
    my @a=[1,2],[3]; my $r = (@a »+=» 1); $r[0][1] = 7; out @a;
    is @out.join('~'), '[[2 7] [4]]', 'my @a=[1,2],[3]; my $r = (@a »+=» 1); $r[0][1] = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; (@a»++)[0] = 7; out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; (@a»++)[0] = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; out @a»++; out @a;
    is @out.join('~'), '[1 2 3]~[2 3 4]', 'my @a=1,2,3; say @a»++; say @a';
}

{
    @out = ();
    my @a=1,2,3; (++«@a)[0] = 7; out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; (++«@a)[0] = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $r := ++«@a; $r[0] = 7; out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; my $r := ++«@a; $r[0] = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; (@a »+» 1)[0] = 7; out @a;
    is @out.join('~'), '[1 2 3]', 'my @a=1,2,3; (@a »+» 1)[0] = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $r = (@a »+» 1); try { $r[0] = 7 }; out $!.^name; out @a;
    is @out.join('~'), 'Nil~[1 2 3]', 'my @a=1,2,3; my $r = (@a »+» 1); try { $r[0] = 7 }; say $!.^name; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b = @a.Seq; $b[0]++; out @a;
    is @out.join('~'), '[2 2 3]', 'my @a=1,2,3; my $b = @a.Seq; $b[0]++; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.Seq[0]++; out @a;
    is @out.join('~'), '[2 2 3]', 'my @a=1,2,3; @a.Seq[0]++; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.Seq[0,1] = 7,8; out @a;
    is @out.join('~'), '[7 8 3]', 'my @a=1,2,3; @a.Seq[0,1] = 7,8; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.Seq.head = 7; out @a;
    is @out.join('~'), '[7 2 3]', 'my @a=1,2,3; @a.Seq.head = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; @a.list.head = 7; out @a;
    is @out.join('~'), '[7 2 3]', 'my @a=1,2,3; @a.list.head = 7; say @a';
}

{
    @out = ();
    my @a=1,2,3; sub f($x is rw) { $x = 8 }; f(@a.Seq[1]); out @a;
    is @out.join('~'), '[1 8 3]', 'my @a=1,2,3; sub f($x is rw) { $x = 8 }; f(@a.Seq[1]); say @a';
}

{
    @out = ();
    my @a=1,2,3; sub f($x is rw) { $x = 8 }; f(@a.Seq.list[1]); out @a;
    is @out.join('~'), '[1 8 3]', 'my @a=1,2,3; sub f($x is rw) { $x = 8 }; f(@a.Seq.list[1]); say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b = @a.lazy; $b[0] = 4; out @a;
    is @out.join('~'), '[4 2 3]', 'my @a=1,2,3; my $b = @a.lazy; $b[0] = 4; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b = @a.lazy; $b[0] += 4; out @a;
    is @out.join('~'), '[5 2 3]', 'my @a=1,2,3; my $b = @a.lazy; $b[0] += 4; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b = @a.map({$_}).lazy; $b[0] += 4; out @a;
    is @out.join('~'), '[5 2 3]', 'my @a=1,2,3; my $b = @a.map({$_}).lazy; $b[0] += 4; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b = @a.lazy.cache; $b[0]++; out @a;
    is @out.join('~'), '[2 2 3]', 'my @a=1,2,3; my $b = @a.lazy.cache; $b[0]++; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $b = @a.lazy.list; $b[0]++; out @a;
    is @out.join('~'), '[2 2 3]', 'my @a=1,2,3; my $b = @a.lazy.list; $b[0]++; say @a';
}

{
    @out = ();
    my @a=1,2,3; (@a.lazy)[0]++; out @a;
    is @out.join('~'), '[2 2 3]', 'my @a=1,2,3; (@a.lazy)[0]++; say @a';
}

{
    @out = ();
    my @a=1,2,3; ++@a.lazy[0]; out @a;
    is @out.join('~'), '[2 2 3]', 'my @a=1,2,3; ++@a.lazy[0]; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $r = (@a »+=» 1); out $r.^name; $r.push(5); out @a, $r;
    is @out.join('~'), 'Array~[2 3 4 5][2 3 4 5]', 'my @a=1,2,3; my $r = (@a »+=» 1); say $r.^name; $r.push(5); say @a, $r';
}

{
    @out = ();
    my @a=1,2; my $r = (@a «+=« (1,2,3,4)); out $r, $r.^name; $r[0]=9; out @a, $r;
    is @out.join('~'), '[5 8 5 8]Array~[9 8][9 8 9 8]', 'my @a=1,2; my $r = (@a «+=« (1,2,3,4)); say $r, $r.^name; $r[0]=9; say @a, $r';
}

{
    @out = ();
    my @a=1,2,3; my $r = (@a »+=« (1,2,3)); $r[1] = 0; out @a; @a[2] = 8; out $r;
    is @out.join('~'), '[2 0 6]~[2 0 8]', 'my @a=1,2,3; my $r = (@a »+=« (1,2,3)); $r[1] = 0; say @a; @a[2] = 8; say $r';
}

{
    @out = ();
    my ($a,$b)=1,2; my $r = (($a,$b) »+=» 1); out $r.^name; $r[0]=7; out $a;
    is @out.join('~'), 'List~7', 'my ($a,$b)=1,2; my $r = (($a,$b) »+=» 1); say $r.^name; $r[0]=7; say $a';
}

{
    @out = ();
    my %h=a=>1; my $r = (%h »+=» 1); %h<a> = 5; %h<b> = 6; out $r;
    is @out.join('~'), '{a => 5, b => 6}', 'my %h=a=>1; my $r = (%h »+=» 1); %h<a> = 5; %h<b> = 6; say $r';
}

{
    @out = ();
    my @a=[1,2],[3]; my $r = (@a »+=» 1); @a[0][0] = 9; out $r; @a[0] = 4; out $r;
    is @out.join('~'), '[[9 3] [4]]~[4 [4]]', 'my @a=[1,2],[3]; my $r = (@a »+=» 1); @a[0][0] = 9; say $r; @a[0] = 4; say $r';
}

{
    @out = ();
    my $x = [1,2]; my $r = ($x »+=» 1); out $r; $r[0] = 9; out $x;
    is @out.join('~'), '[2 3]~[9 3]', 'my $x = [1,2]; my $r = ($x »+=» 1); say $r; $r[0] = 9; say $x';
}

{
    @out = ();
    my $x = [1,2]; $x »+=» 1; out $x;
    is @out.join('~'), '[2 3]', 'my $x = [1,2]; $x »+=» 1; say $x';
}

{
    @out = ();
    my @a=1,2,3; out (@a »+=» 1).sum, (@a »+=» 1).join("-"), (@a »+=» 1).sort;
    is @out.join('~'), '93-4-5(4 5 6)', 'my @a=1,2,3; say (@a »+=» 1).sum, (@a »+=» 1).join("-"), (@a »+=» 1).sort';
}

{
    @out = ();
    my @a=1,2,3; my @b = (@a »+=» 1).grep(* > 2); @b[0]=0; out @a, @b;
    is @out.join('~'), '[2 3 4][0 4]', 'my @a=1,2,3; my @b = (@a »+=» 1).grep(* > 2); @b[0]=0; say @a, @b';
}

{
    @out = ();
    my @a=1,2,3; out ((@a »+=» 1) »+=» 1); out @a;
    is @out.join('~'), '[3 4 5]~[3 4 5]', 'my @a=1,2,3; say ((@a »+=» 1) »+=» 1); say @a';
}

{
    @out = ();
    my @a=1,2,3; out ((@a »+=» 1) »+» 1); out @a;
    is @out.join('~'), '[3 4 5]~[2 3 4]', 'my @a=1,2,3; say ((@a »+=» 1) »+» 1); say @a';
}

{
    @out = ();
    my @a=1,2,3; out (@a »+=» 1) eqv [2,3,4], (@a »+=» 0).raku;
    is @out.join('~'), 'True[2, 3, 4]', 'my @a=1,2,3; say (@a »+=» 1) eqv [2,3,4], (@a »+=» 0).raku';
}

{
    @out = ();
    my int @a=1,2,3; out (@a »+=» 1).^name; my $r = (@a »+=» 1); $r[0] = 9; out @a;
    is @out.join('~'), 'array[int]~[9 4 5]', 'my int @a=1,2,3; say (@a »+=» 1).^name; my $r = (@a »+=» 1); $r[0] = 9; say @a';
}

{
    @out = ();
    my @a=1,2,3; my ($x,$y) = (@a »+=» 1); $x = 9; out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; my ($x,$y) = (@a »+=» 1); $x = 9; say @a';
}

{
    @out = ();
    my @a=1,2,3; sub f(@b) { @b[0] = 5 }; f(@a »+=» 1); out @a;
    is @out.join('~'), '[5 3 4]', 'my @a=1,2,3; sub f(@b) { @b[0] = 5 }; f(@a »+=» 1); say @a';
}

{
    @out = ();
    my @a=1,2,3; sub f(*@b) { @b[0] = 5; @b }; out f(@a »+=» 1); out @a;
    is @out.join('~'), '[5 3 4]~[2 3 4]', 'my @a=1,2,3; sub f(*@b) { @b[0] = 5; @b }; say f(@a »+=» 1); say @a';
}

{
    @out = ();
    my @a=1,2,3; sub f { @a »+=» 1 }; f()[0] = 9; out @a;
    is @out.join('~'), '[9 3 4]', 'my @a=1,2,3; sub f { @a »+=» 1 }; f()[0] = 9; say @a';
}

{
    @out = ();
    my @a=1,2,3; sub f { @a »+=» 1 }; my @c = f(); @c[0] = 9; out @a, @c;
    is @out.join('~'), '[2 3 4][9 3 4]', 'my @a=1,2,3; sub f { @a »+=» 1 }; my @c = f(); @c[0] = 9; say @a, @c';
}

{
    @out = ();
    my @a=1,2,3; out (@a »~=» "x"); out (@a »min=» 2);
    is @out.join('~'), '[1x 2x 3x]~[1x 2 2]', 'my @a=1,2,3; say (@a »~=» "x"); say (@a »min=» 2)';
}

{
    @out = ();
    my @a[2]=1,2; out (@a »+=» 1).^name; (@a »+=» 1)[0] = 9; out @a;
    is @out.join('~'), 'Array~[9 4]', 'my @a[2]=1,2; say (@a »+=» 1).^name; (@a »+=» 1)[0] = 9; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $s = [+] (@a »*=» 2); out $s, @a;
    is @out.join('~'), '12[2 4 6]', 'my @a=1,2,3; my $s = [+] (@a »*=» 2); say $s, @a';
}

{
    @out = ();
    my @a=1,2,3; my $r = [@a »+=» 1]; $r[0] = 0; out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; my $r = [@a »+=» 1]; $r[0] = 0; say @a';
}

{
    @out = ();
    my @a=1,2,3; my $r = {x => (@a »+=» 1)}; $r<x>[0] = 0; out @a;
    is @out.join('~'), '[0 3 4]', 'my @a=1,2,3; my $r = {x => (@a »+=» 1)}; $r<x>[0] = 0; say @a';
}

{
    @out = ();
    my @a=1,2,3; if (@a »+=» 1) { out @a }; out (@a »+=» 1) ~~ (3,4,5);
    is @out.join('~'), '[2 3 4]~True', 'my @a=1,2,3; if (@a »+=» 1) { say @a }; say (@a »+=» 1) ~~ (3,4,5)';
}

{
    @out = ();
    my @a=1,2,3; out to-json(1) if 0; out "{@a »+=» 1}"; out (@a »+=» 1)[1..2];
    is @out.join('~'), '2 3 4~(4 5)', 'my @a=1,2,3; say to-json(1) if 0; say "{@a »+=» 1}"; say (@a »+=» 1)[1..2]';
}

{
    @out = ();
    my @a=1,2,3; (@a »+=» 1)[0,1] = 8,9; out @a;
    is @out.join('~'), '[8 9 4]', 'my @a=1,2,3; (@a »+=» 1)[0,1] = 8,9; say @a';
}

{
    @out = ();
    my @a=1,2,3; (@a »+=» 1).=reverse if 0; my @z = (@a »+=» 1).reverse; @z[0]=0; out @a, @z;
    is @out.join('~'), '[2 3 4][0 3 2]', 'my @a=1,2,3; (@a »+=» 1).=reverse if 0; my @z = (@a »+=» 1).reverse; @z[0]=0; say @a, @z';
}

{
    @out = ();
    my @a=1,2,3; my $r = @a »+=» 1; my $q = @a »+=» 1; out $r, $q;
    is @out.join('~'), '[3 4 5][3 4 5]', 'my @a=1,2,3; my $r = @a »+=» 1; my $q = @a »+=» 1; say $r, $q';
}

{
    @out = ();
    my @a=1,2,3; out (@a »+=» 1, @a »+=» 1);
    is @out.join('~'), '([3 4 5] [3 4 5])', 'my @a=1,2,3; say (@a »+=» 1, @a »+=» 1)';
}

{
    @out = ();
    my @a=1,2,3; out [(@a »+=» 1).list, 5]; out (|(@a »+=» 1), 5);
    is @out.join('~'), '[[2 3 4] 5]~(3 4 5 5)', 'my @a=1,2,3; say [(@a »+=» 1).list, 5]; say (|(@a »+=» 1), 5)';
}

{
    @out = ();
    my Int @a=1,2,3; my $r = (@a »+=» 1); try { $r[0] = "x" }; out $!.^name; out @a;
    is @out.join('~'), 'X::TypeCheck::Assignment~[2 3 4]', 'my Int @a=1,2,3; my $r = (@a »+=» 1); try { $r[0] = "x" }; say $!.^name; say @a';
}

{
    @out = ();
    constant C = (1,2); try { C »+=» 1 }; out $!.^name;
    is @out.join('~'), 'X::Assignment::RO', 'constant C = (1,2); try { C »+=» 1 }; say $!.^name';
}

{
    @out = ();
    my @a = 1,2,3; (@a »=» 3)[0] = 48; out @a;
    is @out.join('~'), '[3 3 3]', 'my @a = 1,2,3; (@a »=» 3)[0] = 48; out @a;';
}

{
    @out = ();
    my %a = a => 1; (%a »=» 3)<a> = 48; out %a;
    is @out.join('~'), '{a => 3}', 'my %a = a => 1; (%a »=» 3)<a> = 48; out %a;';
}

{
    @out = ();
    my @a = 1,2,3; my $r = @a »+=» (1, 2, 3); $r.push(5); @a[0] = 9; out $r, @a;
    is @out.join('~'), '[9 4 6 5][9 4 6]', 'my @a = 1,2,3; my $r = @a »+=» (1, 2, 3); $r.push(5); @a[0] = 9; out $r, @a;';
}

{
    @out = ();
    my @a = 1,2,3; my $r = @a »+=» 1; $r.push(5); @a[0] = 9; out $r, @a;
    is @out.join('~'), '[9 3 4 5][9 3 4 5]', 'my @a = 1,2,3; my $r = @a »+=» 1; $r.push(5); @a[0] = 9; out $r, @a;';
}

{
    @out = ();
    my @a = [1,2],[3,4]; my $r = @a »+=» ((1,2),(3,4)); $r[0].push(6); $r[1][0] = 9; out $r, @a;
    is @out.join('~'), '[[2 4 6] [9 8]][[2 4] [9 8]]', 'my @a = [1,2],[3,4]; my $r = @a »+=» ((1,2),(3,4)); $r[0].push(6); $r[1][0] = 9; out $r, @a;';
}

{
    @out = ();
    my @a = [1,2],[3,4]; my $r = @a »+=» (1,2); $r.push(5); $r[0].push(6); out $r, @a;
    is @out.join('~'), '[[2 3 6] [5 6] 5][[2 3 6] [5 6]]', 'my @a = [1,2],[3,4]; my $r = @a »+=» (1,2); $r.push(5); $r[0].push(6); out $r, @a;';
}

{
    @out = ();
    my $a = [1,2,3]; my $r = ($a »=» (4,5,6)); $r.push(5); $r[0] = 9; out $r, $a;
    is @out.join('~'), '[9 5 6 5][9 5 6]', 'my $a = [1,2,3]; my $r = ($a »=» (4,5,6)); $r.push(5); $r[0] = 9; out $r, $a;';
}

{
    @out = ();
    my Int @a = 1,2,3; out (@a »+=» (1,2,3)).WHAT;
    is @out.join('~'), '(Array[Int])', 'my Int @a = 1,2,3; out (@a »+=» (1,2,3)).WHAT;';
}

{
    @out = ();
    my @a = 1,2,3; (@a »+=» (1,2,3)) = 7, 8; out @a;
    is @out.join('~'), '[2 4 6]', 'my @a = 1,2,3; (@a »+=» (1,2,3)) = 7, 8; out @a;';
}

{
    @out = ();
    sub infix:<pl>($a, $b) { my @i = 1, 2; @i »+=» 1; $a + $b }; my @a = 1,2,3; my $r = @a »pl=» (1,2,3); $r.push(5); out $r, @a;
    is @out.join('~'), '[2 4 6 5][2 4 6]', 'sub infix:<pl>($a, $b) { my @i = 1, 2; @i »+=» 1; $a + $b }; my @a = 1,2,3; my $r = @a »pl=» (1,2,3); $r.push(5); out $r, @a;';
}
