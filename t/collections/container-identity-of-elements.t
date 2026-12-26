use Test;

# `=:=` of an element and a name, a subscript or a call that reaches the same
# container: `my \c := @g[1]; c =:= @g[1]`, `%h<a><b> =:= c`. #24058
plan 77;

is (do { my @o; my @g = 1,2; my \c := @g[1]; @o.push: (c =:= @g[1], @g[1] =:= c).gist;; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my @g = [[1,2],]; my \c := @g[0][1]; @o.push: (c =:= @g[0][1], @g[0][1] =:= c).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my %h = a => {b => 1}; my \c := %h<a><b>; @o.push: (c =:= %h<a><b>, %h<a><b> =:= c).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my @g = 1,2; my $c := @g[1]; @o.push: ($c =:= @g[1], @g[1] =:= $c, $c =:= @g[0]).gist; @o.join("|") }).raku,
    Q｢"(True True False)"｣;
is (do { my @o; my @g = [[1,2],]; my $c := @g[0][1]; @o.push: ($c =:= @g[0][1], @g[0][1] =:= $c, $c =:= @g[0][0]).gist; @o.join("|") }).raku,
    Q｢"(True True False)"｣;
is (do { my @o; my %h = a => {b => 1}; my $c := %h<a><b>; @o.push: ($c =:= %h<a><b>).gist; @o.join("|") }).raku,
    Q｢"True"｣;
is (do { my @o; my %h = a => 1; my \c := %h<a>; @o.push: (c =:= %h<a>).gist; my \d = %h<a>; @o.push: (d =:= %h<a>).gist; @o.join("|") }).raku,
    Q｢"True|True"｣;
is (do { my @o; my @g = 1,2; my \c = @g[1]; @o.push: (c =:= @g[1], c =:= @g[0]).gist; @o.join("|") }).raku,
    Q｢"(True False)"｣;
is (do { my @o; my @g = 1,1; my \c := @g[1]; @o.push: (c =:= @g[0]).gist; @o.push: (@g[0] =:= @g[0]).gist; @o.push: (@g[0] =:= @g[1]).gist; @o.join("|") }).raku,
    Q｢"False|True|False"｣;
is (do { my @o; my @g = [[1,2],]; @o.push: (@g[0][1] =:= @g[0][1], @g[0][1] =:= @g[0][0]).gist;; @o.join("|") }).raku,
    Q｢"(True False)"｣;
is (do { my @o; my %h = a => {b => 1}; @o.push: (%h<a><b> =:= %h<a><b>).gist; @o.join("|") }).raku,
    Q｢"True"｣;
is (do { my @o; my @g = 1,2; sub f(\x) { x =:= @g[1] }; @o.push: (f(@g[1]), f(@g[0]), f(2)).gist; @o.join("|") }).raku,
    Q｢"(True False False)"｣;
is (do { my @o; my @g = 1,2; sub f($x is rw) { $x =:= @g[1] }; @o.push: (f(@g[1]), f(@g[0])).gist; @o.join("|") }).raku,
    Q｢"(True False)"｣;
is (do { my @o; my @g = 1,2; my @h := @g; @o.push: (@h[1] =:= @g[1]).gist; @o.join("|") }).raku,
    Q｢"True"｣;
is (do { my @o; my @g = 1,2; my $r = @g; @o.push: ($r[1] =:= @g[1], @g[1] =:= $r[1]).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my @g = 1,2; my $r = @g; my \c := $r[1]; @o.push: (c =:= @g[1], c =:= $r[1]).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my $z = 1; my @g := ($z, 2); @o.push: (@g[0] =:= $z, $z =:= @g[0]).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my $z = 1; my @g; @g[0] := $z; @o.push: (@g[0] =:= $z, $z =:= @g[0]).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my $z = 1; my %h; %h<a> := $z; @o.push: (%h<a> =:= $z, $z =:= %h<a>).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my @g = 1,2; my \c := @g[5]; @o.push: (c =:= @g[5]).gist; @o.push: (@g.elems).gist; @o.join("|") }).raku,
    Q｢"False|2"｣;
is (do { my @o; my @g; my \c := @g[0][1]; @o.push: (c =:= @g[0][1]).gist; @o.push: (@g.raku).gist; @o.join("|") }).raku,
    Q｢"False|[]"｣;
is (do { my @o; my %h; my \c := %h<a>; @o.push: (c =:= %h<a>).gist; @o.push: (%h.raku).gist; @o.join("|") }).raku,
    Q｢"False|\{}"｣;
is (do { my @o; my @g = 1,2; @o.push: (@g[5] =:= @g[5]).gist; @o.push: (@g.elems).gist; @o.join("|") }).raku,
    Q｢"False|2"｣;
is (do { my @o; my %h; @o.push: (%h<a> =:= %h<a>).gist; @o.push: (%h.elems).gist; @o.join("|") }).raku,
    Q｢"False|0"｣;
is (do { my @o; class Row28 { has @.a; has $.s is rw = 1 }; my $o = Row28.new(a => (1,2)); my \c := $o.a[1]; @o.push: (c =:= $o.a[1], $o.a[1] =:= c).gist; my \s := $o.s; @o.push: (s =:= $o.s, $o.s =:= s).gist; @o.join("|") }).raku,
    Q｢"(True True)|(True True)"｣;
is (do { my @o; my @a = [1,2],; sub g { @a }; my \c := g()[0]; @o.push: (c =:= g()[0], c =:= @a[0]).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my @g = 1,2; my $i = 1; my \c := @g[$i]; @o.push: (c =:= @g[$i], c =:= @g[*-1], c =:= @g[1]).gist; @o.join("|") }).raku,
    Q｢"(True True True)"｣;
is (do { my @o; my %h = a => 1; my $k = "a"; my \c := %h{$k}; @o.push: (c =:= %h{$k}, c =:= %h<a>).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my @g = 1,2; my \c := @g[1]; @o.push: ((c =:= @g[1]).not, !(c =:= @g[1]), (c !=:= @g[1])).gist; @o.join("|") }).raku,
    Q｢"(False False False)"｣;
is (do { my @o; my @g = 1,2; my \c := @g[1]; @g[1] := 5; @o.push: (c =:= @g[1]).gist; @o.join("|") }).raku,
    Q｢"False"｣;
is (do { my @o; my %h = a => {b => 1}; my \c := %h<a>; @o.push: (c =:= %h<a>).gist; my \d := c<b>; @o.push: (d =:= %h<a><b>, d =:= c<b>).gist; @o.join("|") }).raku,
    Q｢"True|(True True)"｣;
is (do { my @o; my $s = [1,2]; my \c := $s[0]; @o.push: (c =:= $s[0], c =:= $s.[0], c =:= $s.AT-POS(0)).gist; @o.join("|") }).raku,
    Q｢"(True True True)"｣;
is (do { my @o; my @g = 1,2; my ($a, $b) := @g; @o.push: ($a =:= @g[0]).gist; @o.join("|") }).raku,
    Q｢"False"｣;
is (do { my @o; my @g = 1,2; my \c := @g[1]; @o.push: (&infix:<=:=>(c, @g[1])).gist; @o.push: ([=:=] c, @g[1]).gist; @o.join("|") }).raku,
    Q｢"True|True"｣;
is (do { my @o; my @g = 1,2; my \c := @g[1]; @o.push: ((c, @g[1]).reduce(&infix:<=:=>)).gist; @o.push: (c.VAR =:= @g[1].VAR).gist; @o.join("|") }).raku,
    Q｢"True|False"｣;
is (do { my @o; my @g = 1,2; @o.push: (@g[0]++ =:= @g[0]).gist; @o.push: (@g[0] =:= 1).gist; my constant K = 3; @o.push: (K =:= K).gist; @o.join("|") }).raku,
    Q｢"False|False|True"｣;
is (do { my @o; my @g = 1,2; my \c := @g[1]; my \d := c; my $e := d; @o.push: (d =:= @g[1], $e =:= @g[1], c =:= $e).gist; @o.join("|") }).raku,
    Q｢"(True True True)"｣;
is (do { my @o; my @g = (1,2),; my \c := @g[0][1]; @o.push: (c =:= @g[0][1]).gist; my @l := (1,2); my \k := @l[0]; @o.push: (k =:= @l[0]).gist; @o.join("|") }).raku,
    Q｢"True|True"｣;
is (do { my @o; my @g = 1,2; my $c := @g[5]; @o.push: ($c =:= @g[5]).gist; my \d := @g[5]; @o.push: (d =:= @g[5]).gist; @o.push: ($c =:= d).gist;; @o.join("|") }).raku,
    Q｢"False|False|False"｣;
is (do { my @o; my @g = 1,2; my $c := @g[5]; $c = 3; @o.push: ($c =:= @g[5]).gist; my \d := @g[6]; d = 1; @o.push: (d =:= @g[6]).gist; @o.join("|") }).raku,
    Q｢"True|True"｣;
is (do { my @o; my %h; my $c := %h<a>; @o.push: ($c =:= %h<a>).gist; $c = 1; @o.push: ($c =:= %h<a>).gist; @o.join("|") }).raku,
    Q｢"False|True"｣;
is (do { my @o; my $c := (1,2)[0]; my $l := (1,2); my $d := $l[0]; @o.push: ($d =:= $l[0], $d =:= $l[1]).gist; @o.join("|") }).raku,
    Q｢"(True False)"｣;
is (do { my @o; my @g = "a","a"; my @h = @g; @o.push: (@g[0] =:= @h[0]).gist; @o.push: (@g[0] =:= @g[1]).gist;; @o.join("|") }).raku,
    Q｢"False|False"｣;
is (do { my @o; my $o = Mu.new; my @g = $o, $o; @o.push: (@g[0] =:= @g[1]).gist; my $l = ($o,$o); @o.push: ($l[0] =:= $l[1]).gist; @o.push: ($l[0] =:= $o).gist; @o.join("|") }).raku,
    Q｢"False|True|True"｣;
is (do { my @o; my @a = 1,2; my @d; @d[0] := @a; @d[1] := @a; @o.push: (@d[0] =:= @a, @d[0] =:= @d[1], @a =:= @d[0]).gist; my \c := @d[0]; @o.push: (c =:= @a, c =:= @d[0], c =:= @d[1]).gist; @o.join("|") }).raku,
    Q｢"(True True True)|(True True True)"｣;
is (do { my @o; my @a = 1,2; my @d = @a, @a; @o.push: (@d[0] =:= @a, @d[0] =:= @d[1]).gist; my \c := @d[0]; @o.push: (c =:= @a, c =:= @d[0], c =:= @d[1]).gist; @o.join("|") }).raku,
    Q｢"(False False)|(False True False)"｣;
is (do { my @o; my \c := 5; my @g = 5,; @o.push: (c =:= @g[0]).gist; my \d = "x"; @o.push: (d =:= @g[0]).gist; @o.push: (c =:= 5).gist; @o.join("|") }).raku,
    Q｢"False|False|True"｣;
is (do { my @o; my $l = (1,2); my \c := $l[0]; @o.push: (c =:= $l[0], $l[0] =:= $l[0]).gist; @o.join("|") }).raku,
    Q｢"(True True)"｣;
is (do { my @o; my $z = 1; my $l = ($z, 2); my \c := $l[0]; @o.push: (c =:= $l[0], c =:= $z, $z =:= $l[0], $l[0] =:= $l[0]).gist; @o.join("|") }).raku,
    Q｢"(True True True True)"｣;
is (do { my @o; my @g = 1,2; my \c := @g[1]; @o.push: (c =:= @g[1], c =:= 2, 2 =:= @g[1], c =:= Nil, @g[1] =:= Any).gist; @o.join("|") }).raku,
    Q｢"(True False False False False)"｣;
is (do { my @o; my @g = 1,2; sub f(\x, \y) { x =:= y }; @o.push: (f(@g[0], @g[0]), f(@g[0], @g[1])).gist; my \c := @g[0]; @o.push: (f(c, @g[0]), f(@g[0], c)).gist; @o.join("|") }).raku,
    Q｢"(True False)|(True True)"｣;
is (do { my @o; my @g = 1,2; sub f(\x) { my \y := @g[1]; x =:= y }; @o.push: (f(@g[1]), f(@g[0])).gist; @o.join("|") }).raku,
    Q｢"(True False)"｣;
is (do { my @o; my %h{Int} = 1 => 2; my \c := %h{1}; @o.push: (c =:= %h{1}, %h{1} =:= %h{1}).gist; my $d := %h{1}; @o.push: ($d =:= %h{1}).gist; @o.join("|") }).raku,
    Q｢"(True True)|True"｣;
is (do { my @o; my %h = a => 1; my $r = %h; @o.push: ($r<a> =:= %h<a>).gist; my %k := %h; @o.push: (%k<a> =:= %h<a>).gist; my \c := $r<a>; @o.push: (c =:= %h<a>).gist; @o.join("|") }).raku,
    Q｢"True|True|True"｣;
is (do { my @o; my @g = [1,2],[3,4]; @o.push: (@g[0][1] =:= @g[0][1], @g[1][1] =:= @g[0][1]).gist; my @x := @g[0]; @o.push: (@x[1] =:= @g[0][1]).gist; my $y = @g[0]; @o.push: ($y[1] =:= @g[0][1]).gist; @o.join("|") }).raku,
    Q｢"(True False)|True|True"｣;
is (do { my @o; my @g = 1,2; my \c := @g[1]; @g = 3,4; @o.push: (c =:= @g[1], c).gist; @o.join("|") }).raku,
    Q｢"(False 2)"｣;
is (do { my @o; my @g = 1,2; my \c := @g[1]; @g.push(3); @g.unshift(0); @o.push: (c =:= @g[2], c =:= @g[1]).gist; @o.join("|") }).raku,
    Q｢"(True False)"｣;
is (do { my @o; my @g = 1,2,3; my \c := @g[1]; my @s := @g[1,2]; @o.push: (c =:= @s[0]).gist; my ($p, \q) := @g[0,1]; @o.push: (q =:= @g[1]).gist; @o.join("|") }).raku,
    Q｢"True|True"｣;
is (do { my @o; my @g = 1,2; @o.push: ((@g[1] =:= (my \c := @g[1]))).gist; @o.push: (((my \d := @g[1]) =:= @g[1])).gist; @o.join("|") }).raku,
    Q｢"True|True"｣;
is (do { my @o; my @g = 1,2; constant X = 5; @o.push: (X =:= @g[1]).gist; @o.push: (True =:= @g[0]).gist; @o.join("|") }).raku,
    Q｢"False|False"｣;
is (do { my @o; my @g = 1,2; @o.push: (@g.first(2) =:= @g[1]).gist; @o.push: (@g.head =:= @g[0]).gist; @o.push: (@g.AT-POS(1) =:= @g[1]).gist; @o.push: (@g[*-1] =:= @g[1]).gist; my $i = 1; @o.push: (@g[$i] =:= @g[1]).gist; @o.join("|") }).raku,
    Q｢"True|True|True|True|True"｣;
is (do { my @o; my @g = 1,2; sub f is rw { @g[1] }; @o.push: (f() =:= @g[1]).gist; sub g { return-rw @g[1] }; @o.push: (@g[1] =:= g()).gist; sub h { @g[1] }; @o.push: (h() =:= @g[1]).gist; @o.join("|") }).raku,
    Q｢"True|True|False"｣;
is (do { my @o; my @g = 1,2; my $n = 0; sub i { $n++; 1 }; my \c := @g[1]; @o.push: (c =:= @g[i()], @g[i()] =:= @g[i()]).gist; @o.push: ($n).gist; @o.join("|") }).raku,
    Q｢"(True True)|3"｣;
is (do { my @o; my @g = 1,2; my $x = 2; my \v = $x; @o.push: (v =:= @g[1], v =:= $x).gist; my \w := $x; @o.push: (w =:= $x).gist; @o.join("|") }).raku,
    Q｢"(False True)|True"｣;
is (do { my @o; my @g; @o.push: (@g[0] =:= @g[0]).gist; @o.push: (@g.elems).gist; my $u; @o.push: ($u[0] =:= $u[0]).gist; @o.push: ($u.raku).gist; my $c := @g[0]; @o.push: ($c =:= @g[0], @g.elems).gist; @o.join("|") }).raku,
    Q｢"False|0|False|Any|(False 0)"｣;
is (do { my @o; my %h = a => 1; @o.push: (%h<a>:exists =:= True).gist; @o.push: (%h<a> =:= %h.AT-KEY("a")).gist; my \c := %h.AT-KEY("a"); @o.push: (c =:= %h<a>).gist; @o.join("|") }).raku,
    Q｢"True|True|True"｣;
is (do { my @o; my @g = 1,2; my $s = @g[1]; @o.push: ($s =:= @g[1]).gist; my $f = -> \x { x =:= @g[1] }; @o.push: ($f(@g[1]), $f($s)).gist; @o.join("|") }).raku,
    Q｢"False|(True False)"｣;
is (do { my @o; my class K { has $.v is rw = 3; method at(\x) { x =:= $!v } }; my $k = K.new; @o.push: ($k.at($k.v), $k.v =:= $k.v).gist; my @g = 3,; my \c := $k.v; @o.push: (c =:= @g[0]).gist; @o.join("|") }).raku,
    Q｢"(True True)|False"｣;

{
    my @g = 1, 2;
    my \c := @g[1];
    my $c := @g[1];
    sub named { (c =:= @g[1], $c =:= @g[1], c =:= @g[0]).raku }
    is named(), '(Bool::True, Bool::True, Bool::False)', 'names a routine reads from outside';
    is -> { (c =:= @g[1], $c =:= @g[1]).raku }(), '(Bool::True, Bool::True)', 'names a closure reads from outside';
    is (for @g -> \x { x =:= @g[1] }).raku, '(Bool::False, Bool::True)', 'a raw loop parameter';
    is (for @g { $_ =:= @g[1] }).raku, '(Bool::False, Bool::True)', 'the topic of a loop';
    is (for @g <-> $x { $x =:= @g[1] }).raku, '(Bool::False, Bool::True)', 'an rw loop parameter';
    is (do given @g[1] { $_ =:= @g[1] }), True, 'the topic of a given';
    is (do with @g[1] -> \w { w =:= @g[1] }), True, 'the parameter of a with';
}
{
    my @g = [[1, 2],];
    my \c := @g[0;1];
    is (c =:= @g[0;1], c =:= @g[0][1], c =:= @g[0;0]).raku, '(Bool::True, Bool::True, Bool::False)', 'a subscript of two dimensions';
    my @s[2;2] = (1, 2), (3, 4);
    my \d := @s[1;1];
    is (d =:= @s[1;1], d =:= @s[1;0]).raku, '(Bool::True, Bool::False)', 'an element of a shaped array';
}
