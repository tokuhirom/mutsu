use Test;

# List methods read what a Proxy element of an Array or a List fetches, and .first and .grep hand on the containers (#26106).

plan 77;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; out @a.grep(5).raku;
    is @out.join('~'), '(5, 5).Seq', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; sa';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; out @a.first(5, :k);
    is @out.join('~'), '0', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; sa';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a.first(5) = 9; out @a.raku;
    is @out.join('~'), '[9, 5]', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; out @a.grep(Int, :k);
    is @out.join('~'), '(0 1)', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; sa';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; out @a.first(Int, :end, :p);
    is @out.join('~'), '1 => 5', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; sa';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; out @a.first(Int) + 1, @a.first(Str).raku;
    is @out.join('~'), '6Nil', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; sa';
}

{
    @out = ();
    my $z="ab"; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; out @a.grep(/a/), @a.first("ab"), @a.grep(Str);
    is @out.join('~'), '(ab)ab(ab)', 'my $z="ab"; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5;';
}

{
    @out = ();
    my $z="ab"; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); $_ = "x" for @a.grep("ab"); out $z;
    is @out.join('~'), 'x', 'my $z="ab"; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); $_ = "x"';
}

{
    @out = ();
    my $z="ab"; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); $_ = "x" for @a.grep(Str); out $z;
    is @out.join('~'), 'x', 'my $z="ab"; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); $_ = "x"';
}

{
    @out = ();
    my $z="ab"; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); out @a.grep({ $_ eq "ab" }), @a.grep(* eq "ab"), @a.first({ $_ eq "ab"});
    is @out.join('~'), '(ab)(ab)ab', 'my $z="ab"; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); say @a.g';
}

{
    @out = ();
    my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); out ($p, 5).grep(5).elems, ($p, 5).first(5, :k), (first 5, $p, 5), (grep 5, $p, 5);
    is @out.join('~'), '205(5 5)', 'my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); say ($p, 5).grep(5';
}

{
    @out = ();
    my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); ($p, 5).first(5) = 9; out $z;
    is @out.join('~'), '9', 'my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); ($p, 5).first(5) =';
}

{
    @out = ();
    my $z=5; my %h; %h<a> := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); out %h.values.grep(5), %h.grep(*.value == 5), %h.first(*.value == 5);
    is @out.join('~'), '(5)(a => 5)a => 5', 'my $z=5; my %h; %h<a> := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); say %h.valu';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; out @a.unique, @a.squish, @a.Set, @a.Bag, @a.max, @a.min, @a.sum;
    is @out.join('~'), '(5)(5)Set(5)Bag(5(2))5510', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; sa';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; out 5 (elem) @a, @a.head, @a.tail, @a.sort, @a.reverse, @a.join("-"), ~@a;
    is @out.join('~'), 'True55(5 5)(5 5)5-55 5', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; sa';
}

{
    @out = ();
    my @b = 5,1,5; my @a := @b[0,1]; my $r := @a.first(5); $r = 8; out @b;
    is @out.join('~'), '[8 1 5]', 'my @b = 5,1,5; my @a := @b[0,1]; my $r := @a.first(5); $r = 8; say @b';
}

{
    @out = ();
    my @b = 5,1,5; my @a := @b[0,1]; for @a.grep(5) { $_ = 8 }; out @b;
    is @out.join('~'), '[8 1 5]', 'my @b = 5,1,5; my @a := @b[0,1]; for @a.grep(5) { $_ = 8 }; say @b';
}

{
    @out = ();
    my @a is default(5) = 1, 2; @a[4] = 5; $_ = 9 for @a.grep(5); out @a;
    is @out.join('~'), '[1 2 9 9 9]', 'my @a is default(5) = 1, 2; @a[4] = 5; $_ = 9 for @a.grep(5); say @a';
}

{
    @out = ();
    my @a is default(5) = 1, 2; @a[4] = 5; my $r := @a.first(5); $r = 9; out @a;
    is @out.join('~'), '[1 2 9 5 5]', 'my @a is default(5) = 1, 2; @a[4] = 5; my $r := @a.first(5); $r = 9; say @a';
}

{
    @out = ();
    my @a is default(5) = 1, 2; @a[4] = 5; out @a.grep(5, :k), @a.first(5, :k);
    is @out.join('~'), '(2 3 4)2', 'my @a is default(5) = 1, 2; @a[4] = 5; say @a.grep(5, :k), @a.first(5, :k)';
}

{
    @out = ();
    my @a; @a[2] = 1; $_ = 9 for @a.grep(Any:U); out @a;
    is @out.join('~'), '[9 9 1]', 'my @a; @a[2] = 1; $_ = 9 for @a.grep(Any:U); say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; my $r := @a.first(Any:U); $r = 9; out @a;
    is @out.join('~'), '[9 (Any) 1]', 'my @a; @a[2] = 1; my $r := @a.first(Any:U); $r = 9; say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; for @a.grep(Any:U) { $_ = 9 }; out @a;
    is @out.join('~'), '[9 9 1]', 'my @a; @a[2] = 1; for @a.grep(Any:U) { $_ = 9 }; say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; my $r := @a.grep(Any:U); $r[0] = 9; out @a;
    is @out.join('~'), '[9 (Any) 1]', 'my @a; @a[2] = 1; my $r := @a.grep(Any:U); $r[0] = 9; say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; @a.grep({ !.defined }).map({ $_ = 9 }); out @a;
    is @out.join('~'), '[9 9 1]', 'my @a; @a[2] = 1; @a.grep({ !.defined }).map({ $_ = 9 }); say @a';
}

{
    @out = ();
    my @a; @a[2]=1; @a.map({ $_ = 9 }); out @a;
    is @out.join('~'), '[9 9 9]', 'my @a; @a[2]=1; @a.map({ $_ = 9 }); say @a';
}

{
    @out = ();
    my @a; @a[2]=1; $_ = 9 for @a.map({$_}); out @a;
    is @out.join('~'), '[9 9 9]', 'my @a; @a[2]=1; $_ = 9 for @a.map({$_}); say @a';
}

{
    @out = ();
    my @a; @a[2]=1; $_ = 9 for @a.grep(*.defined); out @a;
    is @out.join('~'), '[(Any) (Any) 9]', 'my @a; @a[2]=1; $_ = 9 for @a.grep(*.defined); say @a';
}

{
    @out = ();
    my @a; @a[2]=1; $_ = 9 for @a.list.grep(Any:U); out @a;
    is @out.join('~'), '[9 9 1]', 'my @a; @a[2]=1; $_ = 9 for @a.list.grep(Any:U); say @a';
}

{
    @out = ();
    my @b = 5,1,5; my @a := @b[0,1]; for @a.grep(5) { $_ = 8 }; out @b;
    is @out.join('~'), '[8 1 5]', 'my @b = 5,1,5; my @a := @b[0,1]; for @a.grep(5) { $_ = 8 }; say @b';
}

{
    @out = ();
    my @b = 5,1,5; @b[0,1].first(5) = 8; out @b;
    is @out.join('~'), '[8 1 5]', 'my @b = 5,1,5; @b[0,1].first(5) = 8; say @b';
}

{
    @out = ();
    my @b = 5,1,5; my $r := @b[0,1].first(5); $r = 8; out @b;
    is @out.join('~'), '[8 1 5]', 'my @b = 5,1,5; my $r := @b[0,1].first(5); $r = 8; say @b';
}

{
    @out = ();
    my @b = 5,1,5; my \a = @b[0,1]; my $r := a.first(5); $r = 8; out @b;
    is @out.join('~'), '[8 1 5]', 'my @b = 5,1,5; my \\a = @b[0,1]; my $r := a.first(5); $r = 8; say @b';
}

{
    @out = ();
    my ($x,$y)=5,1; my @a := ($x,$y); my $r := @a.first(5); $r = 8; out $x;
    is @out.join('~'), '8', 'my ($x,$y)=5,1; my @a := ($x,$y); my $r := @a.first(5); $r = 8; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; my @a := ($x,$y); my $r := @a.first({ $_ == 5 }); $r = 8; out $x;
    is @out.join('~'), '8', 'my ($x,$y)=5,1; my @a := ($x,$y); my $r := @a.first({ $_ == 5 }); $r = 8; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; my $l = ($x,$y); $l.first(5) = 8; out $x;
    is @out.join('~'), '8', 'my ($x,$y)=5,1; my $l = ($x,$y); $l.first(5) = 8; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; my $l = ($x,$y); my $r := $l.first(5); $r = 8; out $x;
    is @out.join('~'), '8', 'my ($x,$y)=5,1; my $l = ($x,$y); my $r := $l.first(5); $r = 8; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; my $r := ($x,$y).first(5); $r = 8; out $x;
    is @out.join('~'), '8', 'my ($x,$y)=5,1; my $r := ($x,$y).first(5); $r = 8; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; my $r := ($x,$y).first; $r = 8; out $x;
    is @out.join('~'), '8', 'my ($x,$y)=5,1; my $r := ($x,$y).first; $r = 8; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; my $r := ($x,$y).head; $r = 8; out $x;
    is @out.join('~'), '8', 'my ($x,$y)=5,1; my $r := ($x,$y).head; $r = 8; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; my @l := ($x,$y); my $r := @l.head; $r = 8; out $x;
    is @out.join('~'), '8', 'my ($x,$y)=5,1; my @l := ($x,$y); my $r := @l.head; $r = 8; say $x';
}

{
    @out = ();
    my @a; @a[2] = 1; for @a.values { $_ = 9 }; out @a;
    is @out.join('~'), '[9 9 9]', 'my @a; @a[2] = 1; for @a.values { $_ = 9 }; say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; my $r := @a.values[0]; out @a.elems; out @a[0]:exists; $r = 9; out @a;
    is @out.join('~'), '3~False~[9 (Any) 1]', 'my @a; @a[2] = 1; my $r := @a.values[0]; say @a.elems; say @a[0]:exists; $r = 9; say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; my $r := @a.first(Any:U); out @a[0]:exists; $r = 9; out @a;
    is @out.join('~'), 'False~[9 (Any) 1]', 'my @a; @a[2] = 1; my $r := @a.first(Any:U); say @a[0]:exists; $r = 9; say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; my $r := @a.grep(Any:U).List; out @a[0]:exists; @a[2]:delete; out @a.elems;
    is @out.join('~'), 'False~0', 'my @a; @a[2] = 1; my $r := @a.grep(Any:U).List; say @a[0]:exists; @a[2]:delete; say @a.elems';
}

{
    @out = ();
    my @a; @a[2] = 1; my $r := @a.first(Any:U); @a[2]:delete; out @a.elems;
    is @out.join('~'), '0', 'my @a; @a[2] = 1; my $r := @a.first(Any:U); @a[2]:delete; say @a.elems';
}

{
    @out = ();
    my @a; @a[2] = 1; my @r = @a.grep(Any:U); out @r.raku, @a.grep(Any:U).raku, @a.grep(Any:U).elems, @a.grep(Any:U)[0].defined;
    is @out.join('~'), '[Any, Any](Any, Any).Seq2False', 'my @a; @a[2] = 1; my @r = @a.grep(Any:U); say @r.raku, @a.grep(Any:U).raku, @a.grep(Any:U).elems, @a';
}

{
    @out = ();
    my @a; @a[2] = 1; my @r = @a.grep({ $_ = 9 }); out @a;
    is @out.join('~'), '[9 9 9]', 'my @a; @a[2] = 1; my @r = @a.grep({ $_ = 9 }); say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; my @r = @a.grep(-> $x is rw { $x = 9 }); out @a;
    is @out.join('~'), '[9 9 9]', 'my @a; @a[2] = 1; my @r = @a.grep(-> $x is rw { $x = 9 }); say @a';
}

{
    @out = ();
    my @a = 1,2,3,4; @a[2]:delete; @a.grep({True}).sink; my $r = @a.grep({True}).List; @a[3]:delete; out @a.elems;
    is @out.join('~'), '2', 'my @a = 1,2,3,4; @a[2]:delete; @a.grep({True}).sink; my $r = @a.grep({True}).List; @a[3]:delete; say';
}

{
    @out = ();
    my @a = 1,2,3,4; @a[2]:delete; my $r := @a.grep({True}).List; $r[2] = 5; out @a;
    is @out.join('~'), '[1 2 5 4]', 'my @a = 1,2,3,4; @a[2]:delete; my $r := @a.grep({True}).List; $r[2] = 5; say @a';
}

{
    @out = ();
    my @a = 1,2,3,4; @a[2]:delete; my $r := @a.grep({True}).List; out @a[2]:exists; out $r.raku;
    is @out.join('~'), 'False~(1, 2, Any, 4)', 'my @a = 1,2,3,4; @a[2]:delete; my $r := @a.grep({True}).List; say @a[2]:exists; say $r.raku';
}

{
    @out = ();
    my Int @a; @a[2] = 1; my $r := @a.grep(Int:U).List; $r[0] = 5; out @a.raku; try { $r[1] = "x" }; out @a.raku;
    is @out.join('~'), 'Array[Int].new(5, Int, 1)~Array[Int].new(5, Int, 1)', 'my Int @a; @a[2] = 1; my $r := @a.grep(Int:U).List; $r[0] = 5; say @a.raku; try { $r[1] = "x" }; say';
}

{
    @out = ();
    my ($x,$y)=5,1; my $r = ($x,$y).first(5); $r = 8; out $x;
    is @out.join('~'), '5', 'my ($x,$y)=5,1; my $r = ($x,$y).first(5); $r = 8; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; my @r = ($x,$y).first(5); @r[0] = 8; out $x;
    is @out.join('~'), '5', 'my ($x,$y)=5,1; my @r = ($x,$y).first(5); @r[0] = 8; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; sub f { ($x,$y).first(5) }; my $r := f(); try { $r = 8 }; out $x;
    is @out.join('~'), '5', 'my ($x,$y)=5,1; sub f { ($x,$y).first(5) }; my $r := f(); try { $r = 8 }; say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; my $l = ($x,$y); out $l.first(5).VAR.^name; out $l.first(5, :k), $l.first(5, :p).raku, $l.first(5,:kv).raku;
    is @out.join('~'), 'Scalar~00 => 5(0, 5)', 'my ($x,$y)=5,1; my $l = ($x,$y); say $l.first(5).VAR.^name; say $l.first(5, :k), $l.first(5, :p).rak';
}

{
    @out = ();
    my $l = (5,1); out $l.first(5).VAR.^name; my $r := $l.first(5); try { $r = 1 }; out $!.^name;
    is @out.join('~'), 'Int~X::AdHoc', 'my $l = (5,1); say $l.first(5).VAR.^name; my $r := $l.first(5); try { $r = 1 }; say $!.^name';
}

{
    @out = ();
    my ($x,$y)=5,1; my %h = a => ($x,$y).first(5); $x = 7; out %h;
    is @out.join('~'), '{a => 5}', 'my ($x,$y)=5,1; my %h = a => ($x,$y).first(5); $x = 7; say %h';
}

{
    @out = ();
    my ($x,$y)=5,1; my $p = a => ($x,$y).first(5); $x = 7; out $p;
    is @out.join('~'), 'a => 7', 'my ($x,$y)=5,1; my $p = a => ($x,$y).first(5); $x = 7; say $p';
}

{
    @out = ();
    my ($x,$y)=5,1; my $p = (($x,$y).first(5), 3); $x = 7; out $p;
    is @out.join('~'), '(7 3)', 'my ($x,$y)=5,1; my $p = (($x,$y).first(5), 3); $x = 7; say $p';
}

{
    @out = ();
    my ($x,$y)=5,1; sub g($v is rw) { $v++ }; g(($x,$y).first(5)); out $x;
    is @out.join('~'), '6', 'my ($x,$y)=5,1; sub g($v is rw) { $v++ }; g(($x,$y).first(5)); say $x';
}

{
    @out = ();
    my ($x,$y)=5,1; ($x,$y).first(5)++; out $x;
    is @out.join('~'), '6', 'my ($x,$y)=5,1; ($x,$y).first(5)++; say $x';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a[2]=7; out @a.unique;
    is @out.join('~'), '(5 7)', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a';
}

{
    @out = ();
    my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7); out $l.unique;
    is @out.join('~'), '(5 7)', 'my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7)';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a[2]=7; out @a.squish;
    is @out.join('~'), '(5 7)', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a';
}

{
    @out = ();
    my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7); out $l.squish;
    is @out.join('~'), '(5 7)', 'my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7)';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a[2]=7; out @a.repeated;
    is @out.join('~'), '(5)', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a';
}

{
    @out = ();
    my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7); out $l.repeated;
    is @out.join('~'), '(5)', 'my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7)';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a[2]=7; out @a.unique(:as(* % 2));
    is @out.join('~'), '(5)', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a';
}

{
    @out = ();
    my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7); out $l.unique(:as(* % 2));
    is @out.join('~'), '(5)', 'my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7)';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a[2]=7; out @a.squish(:as(* % 2));
    is @out.join('~'), '(5)', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a';
}

{
    @out = ();
    my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7); out $l.squish(:as(* % 2));
    is @out.join('~'), '(5)', 'my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7)';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a[2]=7; out @a.reduce(&infix:<+>);
    is @out.join('~'), '17', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a';
}

{
    @out = ();
    my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7); out $l.reduce(&infix:<+>);
    is @out.join('~'), '17', 'my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7)';
}

{
    @out = ();
    my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a[2]=7; out @a.unique(:with(&[==]));
    is @out.join('~'), '(5 7)', 'my $z=5; my @a; @a[0] := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); @a[1]=5; @a';
}

{
    @out = ();
    my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7); out $l.unique(:with(&[==]));
    is @out.join('~'), '(5 7)', 'my $z=5; my $p := Proxy.new(FETCH => -> $ { $z }, STORE => -> $, $v { $z = $v }); my $l = ($p, 5, 7)';
}
