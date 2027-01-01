use Test;

# `my &c := $x` shares the container of `$x`, for what is built from `&c` too,
# and `my &c := { … }` has none.

plan 42;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; out (a => &c).value.(); &c = { 2 }; out (a => &c).value.();
    is @out.join('~'), '1~2', 'my $c0 = { 1 }; my &c := $c0; say (a => &c).value.(); &c = { 2 }; say (a => &c).value.()';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p = (a => &c); &c = { 2 }; out $p.value.(); out $c0.();
    is @out.join('~'), '2~2', 'my $c0 = { 1 }; my &c := $c0; my $p = (a => &c); &c = { 2 }; say $p.value.(); say $c0.()';
}

{
    @out = ();
    my &c = { 1 }; my $p = (a => &c); &c = { 2 }; out $p.value.(); out (a => &c).value.();
    is @out.join('~'), '2~2', 'my &c = { 1 }; my $p = (a => &c); &c = { 2 }; say $p.value.(); say (a => &c).value.()';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; sub g(:&f) { f() }; out g(f => &c); &c = { 2 }; out g(f => &c);
    is @out.join('~'), '1~2', 'my $c0 = { 1 }; my &c := $c0; sub g(:&f) { f() }; say g(f => &c); &c = { 2 }; say g(f => &c)';
}

{
    @out = ();
    my $c0 = { $_ }; my &c := $c0; out <a b A>.unique(as => &c); &c = { .lc }; out <a b A>.unique(as => &c);
    is @out.join('~'), '(a b A)~(a b)', 'my $c0 = { $_ }; my &c := $c0; say <a b A>.unique(as => &c); &c = { .lc }; say <a b A>.unique(as => ';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; out (:&c).value.(); &c = { 2 }; out (:&c).value.(); $c0 = { 3 }; out (:&c).value.(); out c();
    is @out.join('~'), '1~2~3~3', 'my $c0 = { 1 }; my &c := $c0; say (:&c).value.(); &c = { 2 }; say (:&c).value.(); $c0 = { 3 }; say (';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my @l = &c, 1; &c = { 2 }; out @l[0].(); out (&c, 1)[0].(); out {a => &c}<a>.(); out \(&c)[0].();
    is @out.join('~'), '1~2~2~2', 'my $c0 = { 1 }; my &c := $c0; my @l = &c, 1; &c = { 2 }; say @l[0].(); say (&c, 1)[0].(); say {a => ';
}

{
    @out = ();
    my &x := { 25 }; for &x, 1 { try { $_ = 3 }; out $!.defined; last }; out x();
    is @out.join('~'), 'True~25', 'my &x := { 25 }; for &x, 1 { try { $_ = 3 }; say $!.defined; last }; say x()';
}

{
    @out = ();
    my &x := { 25 }; sub g($y is raw) { try { $y = 3 }; out $!.defined }; g(&x); out x();
    is @out.join('~'), 'True~25', 'my &x := { 25 }; sub g($y is raw) { try { $y = 3 }; say $!.defined }; g(&x); say x()';
}

{
    @out = ();
    my &x := { 25 }; my $l = \(&x); try { $l[0] = { 3 } }; out $!.defined; out x(); try { &x = {3} }; out $!.defined;
    is @out.join('~'), 'True~25~True', 'my &x := { 25 }; my $l = \\(&x); try { $l[0] = { 3 } }; say $!.defined; say x(); try { &x = {3} }; sa';
}

{
    @out = ();
    my &x := { 25 }; my @a := (&x, 1); try { @a[0] = { 3 } }; out $!.defined; out x();
    is @out.join('~'), 'True~25', 'my &x := { 25 }; my @a := (&x, 1); try { @a[0] = { 3 } }; say $!.defined; say x()';
}

{
    @out = ();
    my &x := { 25 }; my &y := &x; try { &y = {3} }; out $!.defined; out x();
    is @out.join('~'), 'True~25', 'my &x := { 25 }; my &y := &x; try { &y = {3} }; say $!.defined; say x()';
}

{
    @out = ();
    my $c0 = { 25 }; my &x := $c0; my $p = k => &x; $p.value = { 50 }; out x(), $c0.();
    is @out.join('~'), '5050', 'my $c0 = { 25 }; my &x := $c0; my $p = k => &x; $p.value = { 50 }; say x(), $c0.()';
}

{
    @out = ();
    my &x = { 25 }; my $p = k => &x; $p.value = { 50 }; out x();
    is @out.join('~'), '50', 'my &x = { 25 }; my $p = k => &x; $p.value = { 50 }; say x()';
}

{
    @out = ();
    my $n = 1; my $m := $n; my $p = k => $m; $p.value = 4; out $n; my $q := 5; my $r = k => $q; try { $r.value = 4 }; out $!.defined;
    is @out.join('~'), '4~True', 'my $n = 1; my $m := $n; my $p = k => $m; $p.value = 4; say $n; my $q := 5; my $r = k => $q; try { $r';
}

{
    @out = ();
    sub g(&x) { my $p = k => &x; try { $p.value = { 50 } }; out $!.defined; x() }; out g({ 1 });
    is @out.join('~'), 'True~1', 'sub g(&x) { my $p = k => &x; try { $p.value = { 50 } }; say $!.defined; x() }; say g({ 1 })';
}

{
    @out = ();
    sub foo { 1 }; my $p = k => &foo; try { $p.value = { 50 } }; out $!.defined; out foo();
    is @out.join('~'), 'True~1', 'sub foo { 1 }; my $p = k => &foo; try { $p.value = { 50 } }; say $!.defined; say foo()';
}

{
    @out = ();
    my &x := { 27 }; try { with &x { $_ = { 58 } } }; out $!.defined; out x();
    is @out.join('~'), 'True~27', 'my &x := { 27 }; try { with &x { $_ = { 58 } } }; say $!.defined; say x()';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p = (a=>&c); &c = { 2 }; out (&c, 1)[0].(); out $c0(); out c(); $c0 = { 3 }; out c(); out $p.value.();
    is @out.join('~'), '2~2~2~3~3', 'my $c0 = { 1 }; my &c := $c0; my $p = (a=>&c); &c = { 2 }; say (&c, 1)[0].(); say $c0(); say c(); $c';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p := (&c,1); $p[0] = { 2 }; out $c0(), c(); try { $c0 = 5 }; out $!.defined; out $c0;
    is @out.join('~'), '22~False~5', 'my $c0 = { 1 }; my &c := $c0; my $p := (&c,1); $p[0] = { 2 }; say $c0(), c(); try { $c0 = 5 }; say $';
}

{
    @out = ();
    my $c0 = { 1 }; my &c; &c := $c0; my $p := (&c,1); &c = { 2 }; out $p[0](); out &c =:= $c0; my $z = { 9 }; &c := $z; out $c0(), c(); &c = { 8 }; out $z(), $c0();
    is @out.join('~'), '2~True~29~82', 'my $c0 = { 1 }; my &c; &c := $c0; my $p := (&c,1); &c = { 2 }; say $p[0](); say &c =:= $c0; my $z = ';
}

{
    @out = ();
    sub f($x) { my &c := $x; try { &c = { 2 } }; out $!.defined; c() }; out f({ 1 });
    is @out.join('~'), 'True~1', 'sub f($x) { my &c := $x; try { &c = { 2 } }; say $!.defined; c() }; say f({ 1 })';
}

{
    @out = ();
    sub f($x is rw) { my &c := $x; &c = { 2 }; c() }; my $q = { 1 }; out f($q); out $q();
    is @out.join('~'), '2~2', 'sub f($x is rw) { my &c := $x; &c = { 2 }; c() }; my $q = { 1 }; say f($q); say $q()';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; sub g { c() }; $c0 = { 2 }; out g(); &c = { 3 }; out g(), $c0(); my &h = { c() }; $c0 = { 4 }; out h();
    is @out.join('~'), '2~33~4', 'my $c0 = { 1 }; my &c := $c0; sub g { c() }; $c0 = { 2 }; say g(); &c = { 3 }; say g(), $c0(); my &h';
}

{
    @out = ();
    my $c0; try { my &c := $c0 }; out $!.defined; my $c1 = 5; try { my &d := $c1 }; out $!.defined;
    is @out.join('~'), 'True~True', 'my $c0; try { my &c := $c0 }; say $!.defined; my $c1 = 5; try { my &d := $c1 }; say $!.defined';
}

{
    @out = ();
    my @a = { 1 }, { 2 }; my &c := @a[0]; &c = { 3 }; out @a[0](); my %h = a => { 1 }; my &d := %h<a>; &d = { 4 }; out %h<a>(); out d();
    is @out.join('~'), '3~4~4', 'my @a = { 1 }, { 2 }; my &c := @a[0]; &c = { 3 }; say @a[0](); my %h = a => { 1 }; my &d := %h<a>; &';
}

{
    @out = ();
    my class A { has $.x is rw; method m { my &c := $!x; &c = { 2 }; $!x() } }; out A.new(x => { 1 }).m; my $o = A.new(x => { 1 }); my &c := $o.x; &c = { 5 }; out $o.x()();
    is @out.join('~'), '2~5', 'my class A { has $.x is rw; method m { my &c := $!x; &c = { 2 }; $!x() } }; say A.new(x => { 1 }).m;';
}

{
    @out = ();
    my $c0 = { 1 }; for 1..2 { my &c := $c0; &c = { $c0 ~~ Callable }; out c() }; my &l = -> { 7 }; my $m := &l; $m = { 8 }; out l();
    is @out.join('~'), 'True~True~8', 'my $c0 = { 1 }; for 1..2 { my &c := $c0; &c = { $c0 ~~ Callable }; say c() }; my &l = -> { 7 }; my $';
}

{
    @out = ();
    my $c0 = { $_ * 2 }; my &c := $c0; out (1,2).map(&c); out (1,2)>>.&c; out 3.&c; $c0 = { $_ * 3 }; out (1,2).map(&c); out 3.&c;
    is @out.join('~'), '(2 4)~(2 4)~6~(3 6)~9', 'my $c0 = { $_ * 2 }; my &c := $c0; say (1,2).map(&c); say (1,2)>>.&c; say 3.&c; $c0 = { $_ * 3 }; sa';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p = (a=>&c); &c = { 2 }; out (&c, 1)[0].(); out (&c, 1)[0].(); out c();
    is @out.join('~'), '2~2~2', 'my $c0 = { 1 }; my &c := $c0; my $p = (a=>&c); &c = { 2 }; say (&c, 1)[0].(); say (&c, 1)[0].(); say';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p = (&c,1); &c = { 2 }; out (&c, 1)[0].(); out c(); out $p[0]();
    is @out.join('~'), '2~2~2', 'my $c0 = { 1 }; my &c := $c0; my $p = (&c,1); &c = { 2 }; say (&c, 1)[0].(); say c(); say $p[0]()';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p := (&c,1); &c = { 2 }; out $p[0]();
    is @out.join('~'), '2', 'my $c0 = { 1 }; my &c := $c0; my $p := (&c,1); &c = { 2 }; say $p[0]()';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p := (&c,1); $c0 = { 2 }; out $p[0]();
    is @out.join('~'), '2', 'my $c0 = { 1 }; my &c := $c0; my $p := (&c,1); $c0 = { 2 }; say $p[0]()';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p := (&c,1); $p[0] = { 2 }; out $c0(), c();
    is @out.join('~'), '22', 'my $c0 = { 1 }; my &c := $c0; my $p := (&c,1); $p[0] = { 2 }; say $c0(), c()';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; out &c =:= $c0;
    is @out.join('~'), 'True', 'my $c0 = { 1 }; my &c := $c0; say &c =:= $c0';
}

{
    @out = ();
    my &c0 = { 1 }; my &c := &c0; my $p := (&c,1); &c = { 2 }; out $p[0](); out &c =:= &c0;
    is @out.join('~'), '2~True', 'my &c0 = { 1 }; my &c := &c0; my $p := (&c,1); &c = { 2 }; say $p[0](); say &c =:= &c0';
}

{
    @out = ();
    my $c0 = { 1 }; my &c; &c := $c0; my $p := (&c,1); &c = { 2 }; out $p[0](); out &c =:= $c0;
    is @out.join('~'), '2~True', 'my $c0 = { 1 }; my &c; &c := $c0; my $p := (&c,1); &c = { 2 }; say $p[0](); say &c =:= $c0';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p = (a => &c); $c0 = 5; out $c0; out $p.value;
    is @out.join('~'), '5~5', 'my $c0 = { 1 }; my &c := $c0; my $p = (a => &c); $c0 = 5; say $c0; say $p.value';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; my $p = \(&c); $c0 = 5; out $c0; out $p[0];
    is @out.join('~'), '5~5', 'my $c0 = { 1 }; my &c := $c0; my $p = \\(&c); $c0 = 5; say $c0; say $p[0]';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; sub g($x is rw) { $x = { 4 } }; g(&c); out $c0(), c(); $c0 = 5; out $c0;
    is @out.join('~'), '44~5', 'my $c0 = { 1 }; my &c := $c0; sub g($x is rw) { $x = { 4 } }; g(&c); say $c0(), c(); $c0 = 5; say $c';
}

{
    @out = ();
    my $c0 = { 1 }; my &c := $c0; for &c { $_ = { 4 } }; out $c0(), c(); $c0 = 5; out $c0;
    is @out.join('~'), '44~5', 'my $c0 = { 1 }; my &c := $c0; for &c { $_ = { 4 } }; say $c0(), c(); $c0 = 5; say $c0';
}

{
    @out = ();
    my &c = { 1 }; my $p := (&c, 1); try { $p[0] = 5 }; out $!.defined; out c();
    is @out.join('~'), 'True~1', 'my &c = { 1 }; my $p := (&c, 1); try { $p[0] = 5 }; say $!.defined; say c()';
}
