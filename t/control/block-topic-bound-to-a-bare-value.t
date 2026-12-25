use Test;

# A block binds its `$_` to the argument itself: a type object, an array or a list
# element has no container behind it (#24179).

plan 110;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my &c = { $_ =:= Int }; @o.push((c(Int)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my &c = { $_ =:= Int }; @o.push((c(Str)).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; my &c = -> $x { $x =:= Int }; @o.push((c(Int)).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; sub f($x) { $x =:= Int }; @o.push((f(Int)).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; sub f(\x) { x =:= Int }; @o.push((f(Int)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; given Int { @o.push(($_ =:= Int).gist) }; @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; for Int { @o.push(($_ =:= Int).gist) }; @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; for Int, Str { @o.push(($_ =:= Int).gist) }; @o.join("|") })).raku,
    Q｢"True|False"｣;
is (e({ my @o; my $x = Int; @o.push(($x =:= Int).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; my $x := Int; @o.push(($x =:= Int).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my $x = Int; my &c = { $_ =:= Int }; @o.push((c($x)).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; my $x = Int; my &c = { $_ =:= $x }; @o.push((c($x)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; @o.push(((Int, Str).map({ $_ =:= Int })).gist); @o.join("|") })).raku,
    Q｢"(True False)"｣;
is (e({ my @o; my @a = Int, Str; @o.push((@a.map({ $_ =:= Int })).gist); @o.join("|") })).raku,
    Q｢"(False False)"｣;
is (e({ my @o; @o.push(((Int, Str).grep({ $_ =:= Int })).gist); @o.join("|") })).raku,
    Q｢"((Int))"｣;
is (e({ my @o; @o.push(((Int, Str).first({ $_ =:= Str })).gist); @o.join("|") })).raku,
    Q｢"(Str)"｣;
is (e({ my @o; my &c = { Int =:= $_ }; @o.push((c(Int)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my &c = { $^a =:= Int }; @o.push((c(Int)).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; my @a = 1,2; @o.push(({ $_ =:= @a }(@a)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = 1,2; my &c = { $_ =:= @a }; @o.push((c(@a)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my %h = a => 1; my &c = { $_ =:= %h }; @o.push((c(%h)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = 1,2; @o.push((@a.tree([{ $_ =:= @a }])).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = 1,2; given @a { @o.push(($_ =:= @a).gist) }; @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = 1,2; sub f($x) { $x =:= @a }; @o.push((f(@a)).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; my @a = 1,2; sub f(\x) { x =:= @a }; @o.push((f(@a)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = 1,2; sub f(@x) { @x =:= @a }; @o.push((f(@a)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my $o = class X { }.new; my &c = { $_ =:= $o }; @o.push((c($o)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my &c = { $_ =:= 5 }; @o.push((c(5)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = 1,2; $_ = @a; @o.push(($_ =:= @a).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; my @a = 1,2; { $_ = @a; @o.push(($_ =:= @a).gist) }(); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; my @a = 1,2; my $r = @a; my &c = { $_ =:= @a }; @o.push((c($r)).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; my @a = 1,2; my $r := @a; my &c = { $_ =:= @a }; @o.push((c($r)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = Int, Str; @o.push((@a.first({ $_ =:= Str })).gist); @o.join("|") })).raku,
    Q｢"Nil"｣;
is (e({ my @o; { $_ = 5 }(Int); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; c(Int); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my @a = 1,2; { $_ = 5 }(@a); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my @a = 1,2; my &c = { $_ = 5 }; c(@a); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_++ }; c(Int); @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; my constant K = 4; my &c = { $_ = 5 }; c(K); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my \k = 4; my &c = { $_ = 5 }; c(k); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my \k = 4; my &c = { $_ =:= k }; @o.push((c(k)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my \k = 4; my &c = { $_ =:= 4 }; @o.push((c(k)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = [1,2],; my &c = { $_ =:= @a[0] }; @o.push((c(@a[0])).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my &c = { $_ =:= Int }; my \t = Int; @o.push((c(t)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; sub f { Int }; my &c = { $_ =:= Int }; @o.push((c(f)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; sub f { my $x = Int; $x }; my &c = { $_ =:= Int }; @o.push((c(f())).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my &c = { $_ =:= Int }; @o.push((c(5.WHAT)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my &c = { $_ =:= Int }; @o.push((c((Int))).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my &c = { $_ =:= Int }; @o.push((c((Int, Str)[0])).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my &c = { $_ =:= IterationEnd }; @o.push((c(IterationEnd)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = 1,2; my &c = { @a =:= $_ }; @o.push((c(@a)).gist); @o.push((c([1,2])).gist); @o.join("|") })).raku,
    Q｢"True|False"｣;
is (e({ my @o; my &c = { $_ === Int && $_ =:= Int }; @o.push(((1, Int).map(&c)).gist); @o.join("|") })).raku,
    Q｢"(False True)"｣;
is (e({ my @o; my @a = 1,2; @o.push((@a.tree({ $_ =:= @a }, { $_ })).gist); @o.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @o; @o.push(((3, Int).sort({ $_ =:= Int }).raku).gist); @o.join("|") })).raku,
    Q｢"(3, Int).Seq"｣;
is (e({ my @o; @o.push(((Int, Str).classify({ $_ =:= Int }).raku).gist); @o.join("|") })).raku,
    Q｢"(my Mu \%\{Mu} = Bool::False => \$[Str], Bool::True => \$[Int])"｣;
is (e({ my @o; my &c = { $_ =:= Int }; given 5 { @o.push((c(Int)).gist) }; @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my &c = { given $_ { $_ =:= Int } }; @o.push((c(Int)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = 1,2; for 1 { my &c = { $_ =:= @a }; @o.push((c(@a)).gist) }; @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; @o.push(((Int, Str).first(* =:= Str)).gist); @o.join("|") })).raku,
    Q｢"(Str)"｣;
is (e({ my @o; my &c = * =:= Int; @o.push((c(Int)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my @a = 1,2; my &c = * =:= @a; @o.push((c(@a)).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; class A62 { method Str { 'q' } }; my &c = { $_ = 5 }; c(A62); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; c(Array[Int]); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my $x = 3; my &c = { $_ =:= $x }; @o.push((c($x)).gist); @o.push((c(3)).gist); @o.join("|") })).raku,
    Q｢"True|False"｣;
is (e({ my @o; my &c = { $_ =:= Any }; @o.push((c(Any)).gist); @o.push((c()).gist); @o.join("|") })).raku,
    Q｢"True|False"｣;
is (e({ my @o; my &c = { $_ = 5 }; my $x = 1; my \k := $x; c(k); @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my &c = { $_ = 5 }; my $x = 1; my \k = $x; c(k); @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my &c = { $_ = 5 }; my @a = 1,2; my \k = @a[0]; c(k); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[5 2]"｣;
is (e({ my @o; my &c = { $_ = 5 }; c([1,2]); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; c({a=>1}); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_[0] = 5; @o.push(($_).gist) }; c([1,2]); @o.join("|") })).raku,
    Q｢"[5 2]"｣;
is (e({ my @o; my &c = { $_[0] = 5; @o.push(($_).gist) }; my @a = 1,2; c(@a); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[5 2]|[5 2]"｣;
is (e({ my @o; my &c = { .push(3); @o.push(($_).gist) }; my @a = 1,2; c(@a); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 2 3]|[1 2 3]"｣;
is (e({ my @o; my &c = { $_<x> = 5; @o.push(($_).gist) }; my %a; c(%a); @o.push((%a).gist); @o.join("|") })).raku,
    Q｢"\{x => 5}|\{x => 5}"｣;
is (e({ my @o; my &c = { $_ = 5 }; my %a; c(%a); @o.push((%a).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; sub f { my $x = 1; $x }; c(f()); @o.push(('ok').gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; sub f is rw { state $x = 1; $x }; c(f()); @o.push((f()).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my &c = { $_ = 5 }; class A78 { has $.x is rw = 1 }; my $o = A78.new; c($o.x); @o.push(($o.x).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my &c = { $_ = 5 }; class B79 { has $.x = 1; method m(&c) { c($!x); $!x } }; @o.push((B79.new.m(&c)).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my &c = { $_ = 5 }; class C { has @.x = 1,2; method m(&c) { c(@!x); @!x } }; @o.push((C.new.m(&c)).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; my @a = 1,2; c(@a[]); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; my @a = 1,2; c(@a[0,1]); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; my $x = 1; c(($x)); @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my &c = { $_ = 5 }; my $x = 1; c(my $y = $x); @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my &c = { $_ = 5 }; c(my $y = 3); @o.push(($y).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my &c = { $_ = 5 }; c(my @y = 3); @o.push((@y).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; c($ = 3); @o.push(('ok').gist); @o.join("|") })).raku,
    Q｢"ok"｣;
is (e({ my @o; my &c = { $_ = 5 }; c(&say); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; c(1..3); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; c((1,2)); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; my $l = (1,2); c($l[0]); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; my $l = (1,2); c($l); @o.push(($l).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my &c = { $_ = 5 }; c(Any); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; my @a = 1,2; my $b := @a; c($b); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; my $b := 3; c($b); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; my $b := Int; c($b); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { s/a/b/; $_ }; my @a = <a b>; @o.push((c(@a)).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ = 5 }; c(try 3); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ .= new; $_ }; @o.push((c(Str).raku).gist); @o.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @o; my &c = { $_ //= 4; $_ }; @o.push((c(Str).raku).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { $_ += 4; $_ }; @o.push((c(Int).raku).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my &c = { my $r := $_; $r = 4; $_ }; @o.push((c(Int).raku).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; sub g(&c) { c(Int) }; g { $_ = 5 }; @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; sub g(&c) { my @a = 1,2; c(@a); @o.push((@a).gist) }; g { $_ = 5 }; @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my %h = a => { $_ = 5 }; %h<a>(Int); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; Int.&{ $_ = 5 }; @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my @a = 1,2; @a.&{ $_ = 5 }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my @a = 1,2; @o.push((@a.&{ $_ =:= @a }).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; @o.push((Int.&{ $_ =:= Int }).gist); @o.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @o; my $x = 3; $x.&{ $_ = 5 }; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"5"｣;
