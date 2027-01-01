use Test;

# An EVAL reads the variables its code can see, not a caller's of the same name, and hands on their containers.

plan 55;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $q="top"; sub f { EVAL q/$q/ }; { my $q="blk"; out f };
    is @out.join('~'), 'top', 'my $q="top"; sub f { EVAL q/$q/ }; { my $q="blk"; say f }';
}

{
    @out = ();
    my $q="top"; sub f { EVAL(q/$q/) = 5 }; { my $q="blk"; f; out $q }; out $q;
    is @out.join('~'), 'blk~5', 'my $q="top"; sub f { EVAL(q/$q/) = 5 }; { my $q="blk"; f; say $q }; say $q';
}

{
    @out = ();
    my $q="top"; sub f { EVAL q/$q = 5/ }; { my $q="blk"; out f; out $q }; out $q;
    is @out.join('~'), '5~blk~5', 'my $q="top"; sub f { EVAL q/$q = 5/ }; { my $q="blk"; say f; say $q }; say $q';
}

{
    @out = ();
    my $q="top"; sub f { EVAL q/$q = 5; $q/ }; { my $q="blk"; out f; out $q }; out $q;
    is @out.join('~'), '5~blk~5', 'my $q="top"; sub f { EVAL q/$q = 5; $q/ }; { my $q="blk"; say f; say $q }; say $q';
}

{
    @out = ();
    my $E=50; sub s { EVAL q/my $E = 3; $E/ }; out s; out $E; out s;
    is @out.join('~'), '3~50~3', 'my $E=50; sub s { EVAL q/my $E = 3; $E/ }; say s; say $E; say s';
}

{
    @out = ();
    my $e=50; sub s { EVAL q/my $e = 3; $e/ }; out s; out $e;
    is @out.join('~'), '3~50', 'my $e=50; sub s { EVAL q/my $e = 3; $e/ }; say s; say $e';
}

{
    @out = ();
    my $e=50; sub s { EVAL q/my $e = 3; $e++; $e/ }; out s; out $e;
    is @out.join('~'), '4~50', 'my $e=50; sub s { EVAL q/my $e = 3; $e++; $e/ }; say s; say $e';
}

{
    @out = ();
    my $e=50; sub s { EVAL q/$e/ }; EVAL q/$e = 4; $e/; out s; out $e;
    is @out.join('~'), '4~4', 'my $e=50; sub s { EVAL q/$e/ }; EVAL q/$e = 4; $e/; say s; say $e';
}

{
    @out = ();
    my $e=50; { my $e = 3; EVAL q/$e/; $e++; out EVAL q/$e/ }; out $e;
    is @out.join('~'), '4~50', 'my $e=50; { my $e = 3; EVAL q/$e/; $e++; say EVAL q/$e/ }; say $e';
}

{
    @out = ();
    my \z = Array[Int]; out z;
    is @out.join('~'), '(Array[Int])', 'my \\z = Array[Int]; say z';
}

{
    @out = ();
    my $t := Array[Any]; out $t;
    is @out.join('~'), '(Array[Any])', 'my $t := Array[Any]; say $t';
}

{
    @out = ();
    my $t := Array[Int]; my $s := $t; out $s;
    is @out.join('~'), '(Array[Int])', 'my $t := Array[Int]; my $s := $t; say $s';
}

{
    @out = ();
    role R[::T] { }; my $t := R[Int]; out $t; my \u = R[Any]; out u;
    is @out.join('~'), '(R[Int])~(R[Any])', 'role R[::T] { }; my $t := R[Int]; say $t; my \\u = R[Any]; say u';
}

{
    @out = ();
    role R[::T] { }; sub f is rw { R[Int] }; out f;
    is @out.join('~'), '(R[Int])', 'role R[::T] { }; sub f is rw { R[Int] }; say f';
}

{
    @out = ();
    out EVAL q/Array[Int]/; out EVAL q/Hash[Int,Str]/;
    is @out.join('~'), '(Array[Int])~(Hash[Int,Str])', 'say EVAL q/Array[Int]/; say EVAL q/Hash[Int,Str]/';
}

{
    @out = ();
    out EVAL q/Array[Any]/;
    is @out.join('~'), '(Array[Any])', 'say EVAL q/Array[Any]/';
}

{
    @out = ();
    my $x = "T"; package P { my $x = "P"; my $c = { my $x = 1; our sub f { EVAL q[$x] } } }; out P::f().raku; out $x;
    is @out.join('~'), 'Any~T', 'my $x = "T"; package P { my $x = "P"; my $c = { my $x = 1; our sub f { EVAL q[$x] } } }; say P::f().';
}

{
    @out = ();
    constant $x = 5; { my $x = 1; out in-eval() }; sub in-eval { EVAL '$x' };
    is @out.join('~'), '5', 'constant $x = 5; { my $x = 1; say in-eval() }; sub in-eval { EVAL \'$x\' }';
}

{
    @out = ();
    sub m($x is rw) is rw { $x }; my %h; m(%h<a>)<b> = 7; out %h;
    is @out.join('~'), '{a => {b => 7}}', 'sub m($x is rw) is rw { $x }; my %h; m(%h<a>)<b> = 7; say %h';
}

{
    @out = ();
    sub m($x is rw) is rw { $x }; my @h; m(@h[1])<b> = 7; out @h;
    is @out.join('~'), '[(Any) {b => 7}]', 'sub m($x is rw) is rw { $x }; my @h; m(@h[1])<b> = 7; say @h';
}

{
    @out = ();
    my class H is Hash { method AT-KEY($key) is rw { my $val := callsame; $val }; method acc is rw { self.AT-KEY("a") } }; my $h = H.new; $h.acc = 3; out $h<a>;
    is @out.join('~'), '3', 'my class H is Hash { method AT-KEY($key) is rw { my $val := callsame; $val }; method acc is rw { sel';
}

{
    @out = ();
    sub f { my $x = 1; my $r = { EVAL q/$x/ }; $x = 2; $r() }; my $x = 9; out f;
    is @out.join('~'), '2', 'sub f { my $x = 1; my $r = { EVAL q/$x/ }; $x = 2; $r() }; my $x = 9; say f';
}

{
    @out = ();
    my $x = 9; sub f($x) { EVAL q/$x/ }; out f(3); out $x;
    is @out.join('~'), '3~9', 'my $x = 9; sub f($x) { EVAL q/$x/ }; say f(3); say $x';
}

{
    @out = ();
    my $x = 9; sub f($x is copy) { EVAL(q/$x/) = 4; $x }; out f(3); out $x;
    is @out.join('~'), '4~9', 'my $x = 9; sub f($x is copy) { EVAL(q/$x/) = 4; $x }; say f(3); say $x';
}

{
    @out = ();
    my $x = 9; my @r = (1,2).map: { my $x = $_; EVAL q/$x/ }; out @r, $x;
    is @out.join('~'), '[1 2]9', 'my $x = 9; my @r = (1,2).map: { my $x = $_; EVAL q/$x/ }; say @r, $x';
}

{
    @out = ();
    my $x = (1,2); sub f { EVAL q/$x/ }; { my $x = (3,4); out f }; f; out $x;
    is @out.join('~'), '(1 2)~(1 2)', 'my $x = (1,2); sub f { EVAL q/$x/ }; { my $x = (3,4); say f }; f; say $x';
}

{
    @out = ();
    my $x = "a"; sub f is rw { EVAL q/$x/ }; { my $x = "a"; f() = 5; out $x }; out $x;
    is @out.join('~'), 'a~5', 'my $x = "a"; sub f is rw { EVAL q/$x/ }; { my $x = "a"; f() = 5; say $x }; say $x';
}

{
    @out = ();
    my $v = "s".lc; sub f { out EVAL('my $v = 8; $v'); 1 }; {  f; out $v }; out $v;
    is @out.join('~'), '8~s~s', 'my $v = "s".lc; sub f { say EVAL(\'my $v = 8; $v\'); 1 }; {  f; say $v }; say $v';
}

{
    @out = ();
    my $v = (1,2); sub f { my $r = EVAL('$v'); $r = 4; 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '9~(1 2)', 'my $v = (1,2); sub f { my $r = EVAL(\'$v\'); $r = 4; 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my $v = "s".lc; sub f { my $r = EVAL('if 1 { $v }'); $r = 4; 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '[9]~s', 'my $v = "s".lc; sub f { my $r = EVAL(\'if 1 { $v }\'); $r = 4; 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my Int $v = 3; sub f { EVAL('($v)') = 5; 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '[9]~5', 'my Int $v = 3; sub f { EVAL(\'($v)\') = 5; 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my $v = 1; sub f { my $r = EVAL('$v'); $r = 4; 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '[9]~1', 'my $v = 1; sub f { my $r = EVAL(\'$v\'); $r = 4; 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my $v = "s".lc; sub f { EVAL('my $v = 8')++; 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '[9]~s', 'my $v = "s".lc; sub f { EVAL(\'my $v = 8\')++; 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my $v = 1; sub f { EVAL('if 1 { $v }') = 5; 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '9~5', 'my $v = 1; sub f { EVAL(\'if 1 { $v }\') = 5; 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my $v = (1,2); sub f { my $r = EVAL('my $v = 8; $v'); $r = 4; 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '[9]~(1 2)', 'my $v = (1,2); sub f { my $r = EVAL(\'my $v = 8; $v\'); $r = 4; 1 }; { my $v = [9]; f; say $v }; say $';
}

{
    @out = ();
    my $v = "s".lc; sub f { EVAL('my $v = 8') = 5; 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '9~s', 'my $v = "s".lc; sub f { EVAL(\'my $v = 8\') = 5; 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my $v = (1,2); sub f { out EVAL('$v'); 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '(1 2)~[9]~(1 2)', 'my $v = (1,2); sub f { say EVAL(\'$v\'); 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my $v = "s".lc; sub f { EVAL('{ $v }()')++; 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '[9]~t', 'my $v = "s".lc; sub f { EVAL(\'{ $v }()\')++; 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my $v; sub f { EVAL('my $v = 8') = 5; 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '[9]~(Any)', 'my $v; sub f { EVAL(\'my $v = 8\') = 5; 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my $v = 1; sub f { out EVAL('{ $v }()'); 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '1~9~1', 'my $v = 1; sub f { say EVAL(\'{ $v }()\'); 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my Int $v = 3; sub f { out EVAL('$v'); 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '3~9~3', 'my Int $v = 3; sub f { say EVAL(\'$v\'); 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my Int $v = 3; sub f { my $r := EVAL('if 1 { $v }'); $r = 6; 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '9~6', 'my Int $v = 3; sub f { my $r := EVAL(\'if 1 { $v }\'); $r = 6; 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my $v = "s".lc; sub f { out EVAL('$v'); 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), 's~[9]~s', 'my $v = "s".lc; sub f { say EVAL(\'$v\'); 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my $v; sub f { my $r := EVAL('if 1 { $v }'); $r = 6; 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '9~6', 'my $v; sub f { my $r := EVAL(\'if 1 { $v }\'); $r = 6; 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my $v = (1,2); sub f { EVAL('($v)') = 5; 1 }; {  f; out $v }; out $v;
    is @out.join('~'), '5~5', 'my $v = (1,2); sub f { EVAL(\'($v)\') = 5; 1 }; {  f; say $v }; say $v';
}

{
    @out = ();
    my $v; sub f { out EVAL('$v = 7'); 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '7~[9]~7', 'my $v; sub f { say EVAL(\'$v = 7\'); 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my $v; sub f { my $r = EVAL('if 1 { $v }'); $r = 4; 1 }; {  f; out $v }; out $v;
    is @out.join('~'), '(Any)~(Any)', 'my $v; sub f { my $r = EVAL(\'if 1 { $v }\'); $r = 4; 1 }; {  f; say $v }; say $v';
}

{
    @out = ();
    my $v = "s".lc; sub f { my $r := EVAL('my $v = 8'); $r = 6; 1 }; { my $v = [9]; f; out $v }; out $v;
    is @out.join('~'), '[9]~s', 'my $v = "s".lc; sub f { my $r := EVAL(\'my $v = 8\'); $r = 6; 1 }; { my $v = [9]; f; say $v }; say $v';
}

{
    @out = ();
    my Int $v = 3; sub f { my $r := EVAL('$v = 7'); $r = 6; 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '9~6', 'my Int $v = 3; sub f { my $r := EVAL(\'$v = 7\'); $r = 6; 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my Int $v = 3; sub f { EVAL('my $v = 8; $v')++; 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '9~3', 'my Int $v = 3; sub f { EVAL(\'my $v = 8; $v\')++; 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my $v; sub f { out EVAL('{ $v }()'); 1 }; { my $v = 9; f; out $v }; out $v;
    is @out.join('~'), '(Any)~9~(Any)', 'my $v; sub f { say EVAL(\'{ $v }()\'); 1 }; { my $v = 9; f; say $v }; say $v';
}

{
    @out = ();
    my $v = 1; sub f { out EVAL('($v)'); 1 }; {  f; out $v }; out $v;
    is @out.join('~'), '1~1~1', 'my $v = 1; sub f { say EVAL(\'($v)\'); 1 }; {  f; say $v }; say $v';
}

{
    @out = ();
    my $v; sub f { my $r := EVAL('my $w := $v; $w'); $r = 6; 1 }; {  f; out $v }; out $v;
    is @out.join('~'), '6~6', 'my $v; sub f { my $r := EVAL(\'my $w := $v; $w\'); $r = 6; 1 }; {  f; say $v }; say $v';
}

{
    @out = ();
    my $v = "s".lc; sub f { my $r := EVAL('($v)'); $r = 6; 1 }; {  f; out $v }; out $v;
    is @out.join('~'), '6~6', 'my $v = "s".lc; sub f { my $r := EVAL(\'($v)\'); $r = 6; 1 }; {  f; say $v }; say $v';
}

{
    @out = ();
    my Int $v = 3; sub f { my $r := EVAL('my $v = 8; $v'); $r = 6; 1 }; {  f; out $v }; out $v;
    is @out.join('~'), '3~3', 'my Int $v = 3; sub f { my $r := EVAL(\'my $v = 8; $v\'); $r = 6; 1 }; {  f; say $v }; say $v';
}
