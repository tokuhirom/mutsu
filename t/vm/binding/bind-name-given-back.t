use Test;
use MONKEY-SEE-NO-EVAL;

# A rebound inner variable gives its name back; a str slot holds nqp::null_s.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 74;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q«my $y = 20; sub run { my $x = 1; (1..2).map({ if 1 { my $x; $x := $y; $x++ }; $x }).eager }; say run; say $y»,
    "(1 1)\n22\n";
shows Q«my $y = 20; sub run { my $x = 1; (1..2).map({ { my $x; $x := $y; $x++ }; $x }).eager }; say run; say $y»,
    "(1 1)\n22\n";
shows Q«my $y = 20; sub run { my $x = 1; (1..2).map({ { my $x = 5; { my $x; $x := $y } }; $x }).eager }; say run; say $y»,
    "(1 1)\n20\n";
shows Q«my $y = 20; sub run { my $x = 1; my &c = { if 1 { my $x; $x := $y; $x++ }; $x }; c() + c() }; say run; say $y»,
    "2\n22\n";
shows Q«my $y = 20; sub run { my $x = 1; my &c = { if 1 { my $x; $x := $y; $x++ }; $x++; $x }; c() + c() }; say run; say $y»,
    "6\n22\n";
shows Q«my $y = 20; sub run { my $x = 1; my @g = gather { if 1 { my $x; $x := $y; $x++ }; take $x; $x++; take $x }; @g }; say run; say $y»,
    "[1 2]\n21\n";
shows Q«my $y = 20; sub run($x) { (1..2).map({ if 1 { my $x; $x := $y; $x++ }; $x }).eager }; say run(3); say $y»,
    "(3 3)\n22\n";
shows Q«my $y = 20; sub run { my $x = 1; (1..2).map({ once { my $x := $y; $x++ }; $x }).eager }; say run; say $y»,
    "(1 1)\n21\n";
shows Q«my $y = 20; sub run { my $x = 1; (1..2).map({ for 1..2 { my $x := $y; $x++ }; $x }).eager }; say run; say $y»,
    "(1 1)\n24\n";
shows Q«my $y = 20; my $x = 1; my @r = (1..2).map({ if 1 { my $x := $y; $x++ }; $x }); say @r; say $y»,
    "[1 1]\n22\n";
shows Q«my $y = 20; sub run { for ^2 { my $x = 5; once { my $x := $y; temp $x = 90 }; $x++ } }; run; run; say $y»,
    "20\n";
shows Q«my $y = 20; sub run { (^2).map({ my $x = 5; once { my $x := $y; temp $x = 90 }; $x = 60 }).eager }; run; run; say $y»,
    "20\n";
shows Q«my $y = 20; sub run { for ^2 { my $x = 5; once { my $x := $y; $x = 90 }; $x++ } }; run; run; say $y»,
    "90\n";
shows Q«my $y = 20; sub run { my @g = gather { my $x = 5; once { my $x := $y; temp $x = 90 }; $x = 60; take $x }; @g }; say run; run; say $y»,
    "[60]\n20\n";
shows Q«my $y = 20; sub run { for ^2 { my $x = 5; if 1 { my $x := $y; temp $x = 90 }; $x++ } }; run; run; say $y»,
    "20\n";
shows Q«my $y = 20; sub run { for ^2 { my $x = 5; { my $x := $y; temp $x = 90 }; $x++; say $x } }; run; run; say $y»,
    "6\n6\n6\n6\n20\n";
shows Q«my $y = 20; sub run { for ^2 { my $x = 5; once { my $x := $y; let $x = 90; Nil }; $x++; say $x } }; run; run; say $y»,
    "6\n6\n6\n6\n20\n";
shows Q«my $q = 40; sub run($n) { my $x = 1; my $r = (try do { my $x := $q; for ^2 { my $x = 7; $x++ }; ++$x; $x }) // "E"; $x++; $r }; say run(1), " ", run(2), " $q"»,
    "41 42 42\n";
shows Q«my $q = 40; sub run($n) { my $x = 1; my $r = do { my $x := $q; for ^2 { my $x = 7; $x++ }; ++$x; $x }; $x++; $r }; say run(1), " ", run(2), " $q"»,
    "41 42 42\n";
shows Q«my $q = 40; sub run($n) { my $x = 1; my $r = (try do { my $x := $q; ++$x; $x }) // "E"; $x++; $r }; say run(1), " ", run(2), " $q"»,
    "41 42 42\n";
shows Q«my $q = 40; sub run($n) { my $x = 1; my $r = (try { my $x := $q; for ^2 { my $x = 7; $x++ }; ++$x; $x }) // "E"; $x++; $r }; say run(1), " ", run(2), " $q"»,
    "41 42 42\n";
shows Q«my $q = 40; sub run($n) { my $x = 1; my $r = do { my $x := $q; if 1 { my $x = 7; $x++ }; ++$x; $x }; $x++; $r ~ $x }; say run(1), " ", run(2), " $q"»,
    "412 422 42\n";
shows Q«my $q = 40; sub run($n) { my $x = 1; { my $x := $q; for ^2 { my $x = 7; $x++ }; ++$x; }; $x++; $x }; say run(1), " ", run(2), " $q"»,
    "2 2 42\n";
shows Q«use nqp; my class A { has str $!n; method m { $!n = nqp::null_s; nqp::isnull_s($!n) } }; say A.new.m»,
    "1\n";
shows Q«use nqp; my class A { has str $!n; method m { $!n = "a"; $!n = nqp::null_s; nqp::isnull_s($!n) } }; say A.new.m»,
    "1\n";
shows Q«use nqp; my str $n = "a"; $n = nqp::null_s; say nqp::isnull_s($n)»,
    "1\n";
shows Q«use nqp; my class A { has str $!n; method m { nqp::bindattr_s(self, A, '$!n', nqp::null_s); nqp::isnull_s($!n) } }; say A.new.m»,
    "1\n";
shows Q«use nqp; my str $n = nqp::null_s; say nqp::isnull_s($n)»,
    "1\n";
shows Q«use nqp; my class A { has str $.n is rw }; my $a = A.new; $a.n = nqp::null_s; say nqp::isnull_s($a.n)»,
    "1\n";
shows Q«use nqp; sub f(str $x) { nqp::isnull_s($x) }; say f(nqp::null_s)»,
    "1\n";
shows Q«use nqp; my class A { has str $!n; method m { $!n = Nil } }; say A.new.m»,
    "ERR Cannot unbox a type object (Nil) to a str.";
shows Q«use nqp; my class A { has str $.n; }; my $a = A.new; A.^attributes[0].set_value($a, nqp::null_s); say nqp::isnull_s($a.n)»,
    "1\n";
shows Q«use nqp; my str $n = "a"; $n = nqp::null_s; $n = "b"; say $n, nqp::isnull_s($n)»,
    "b0\n";
shows Q«use nqp; my str $n = nqp::null_s; say $n ?? 1 !! 0»,
    "0\n";
shows Q«use nqp; my str $n; $n = Nil»,
    "ERR Cannot unbox a type object (Nil) to a str.";
shows Q«use nqp; my str $n; $n = Str»,
    "ERR Cannot unbox a type object (Str) to a str.";
shows Q«use nqp; my class A { has str $!n; method m { $!n = nqp::null_s; $!n = "x"; $!n } }; say A.new.m»,
    "x\n";
shows Q«use nqp; my class A { has str $!n; method m { $!n = nqp::null_s; my $l := nqp::list_s; nqp::push_s($l, $!n) unless nqp::isnull_s($!n); nqp::elems($l) } }; say A.new.m»,
    "0\n";
shows Q«use nqp; my class A { has str $!n; method m { $!n = nqp::null_s; $!n ?? 1 !! 2 } }; say A.new.m»,
    "2\n";
shows Q«my $y = 20; sub run { my $x = 1; (1..2).map({ if 1 { my $x; $x := $y; $x++ }; (1..2).map({ $x }).eager.join }).eager }; say run; say $y»,
    "(11 11)\n22\n";
shows Q«my $y = 20; sub run { my $x = 1; (1..2).map({ unless 0 { my $x := $y; $x++ }; $x += 2; +$x }).eager }; say run; say $y»,
    "(3 5)\n22\n";
shows Q«my $y = 20; sub run { my $x = 1; (1..2).map({ for 1..2 { my $x; $x := $y; $x++ }; +$x++ }).eager }; say run; say $y»,
    "(1 2)\n24\n";
shows Q«my $y = 20; sub run { my $x = 1; my &c = { if 1 { my $x; $x := $y }; if 1 { my $x; $x := 7 }; $x }; c() ~ c() ~ $x }; say run; say $y»,
    "111\n20\n";
shows Q«my $y = 20; sub run { my $x = 1; my &c = { if 1 { my $x; $x := $y; if 1 { my $x = 3; $x++ }; $x++ }; $x }; c() ~ c() ~ $x }; say run; say $y»,
    "111\n22\n";
shows Q«my $y = 20; sub run { my Int $x = 1; my &c = { if 1 { my Int $x; $x := $y; $x++ }; $x++; +$x }; c() ~ c() ~ $x }; say run; say $y»,
    "233\n22\n";
shows Q«my @y = 20, 21; sub run { my @x = 1, 2; my &c = { if 1 { my @x := @y; @x.push(1) }; @x.push(5); @x.elems }; c() ~ c() ~ @x }; say run; say @y»,
    "341 2 5 5\n[20 21 1 1]\n";
shows Q«my %y = a => 1; sub run { my %x = b => 1; my &c = { if 1 { my %x := %y; %x<c> = 1 }; %x<d>++; %x.elems }; c() ~ c() }; say run; say %y.keys.sort»,
    "22\n(a c)\n";
shows Q«my $y = 20; sub run { my $x = 1; my &c = { if 1 { my $x; $x := $y; $x++; return $x if 0 }; $x }; my &d = { $x++ }; d(); c() }; say run; say $y»,
    "2\n21\n";
shows Q«my $y = 20; sub run { my $x = 1; my &c = { my $r = do { my $x := $y; $x++; $x }; $x++; "$r $x" }; c() ~ c() }; say run; say $y»,
    "21 222 3\n22\n";
shows Q«my $y = 20; sub run { my $x = 1; my $r = do { my $x := $y; my &h = { $x++ }; h(); $x }; $x++; "$r $x" }; say run; say run; say $y»,
    "21 2\n22 2\n22\n";
shows Q«my $y = 20; sub run { my $x = 1; my $r = do { my $x; $x := $y; $x = 30; +$x }; $x = 2; "$r $x" }; say run; say $y»,
    "30 2\n30\n";
shows Q«my $y = 20; sub run { my $x = 1; my $r = do if 1 { my $x := $y; $x = 30; +$x }; $x = 2; "$r $x" }; say run; say $y»,
    "30 2\n30\n";
shows Q«my $y = 20; sub run { my $x = 1; my $r = do { my $x := $y; do { my $x = 4; $x++ }; $x++; +$x }; $x = 2; "$r $x" }; say run; say $y»,
    "21 2\n21\n";
shows Q«my $y = 20; sub run { my $x = 1; $x := $y; my $r = do { my $x = 3; $x++; $x }; $x++; "$r $x" }; say run; say $y»,
    "4 21\n21\n";
shows Q«my $y = 20; sub run { my $x = 1; do { $x := $y }; $x++; $x }; say run; say $y»,
    "21\n21\n";
shows Q«my $y = 20; sub run { my $x = 1; my $z = 2; once { my $x := $y; $z = $x }; $x++; "$x $z" }; say run; say run; say $y»,
    "2 20\n2 2\n20\n";
shows Q«my $y = 20; sub run { my $x = 1; my $r = once { my $x = 5; $x + 1 }; "$x $r" }; say run; say run»,
    "1 6\n1 6\n";
shows Q«my $y = 20; sub run { my $x = 1; once { my $z = 5; $x = $z }; $x }; say run; say run»,
    "5\n1\n";
shows Q«sub run { my &f; once { my $c = 3; &f = { $c++ } }; &f ?? f() ~ f() !! "none" }; say run; say run»,
    "34\nnone\n";
shows Q«sub run { my @r; for ^3 { once { my @a = 1, 2; @r.push(@a.elems) }; @r.push($_) }; @r }; say run»,
    "[2 0 1 2]\n";
shows Q«sub run { for ^3 { once { my $z = 1; next if $_ == 0 }; return $_ } }; say run»,
    "1\n";
shows Q«sub run($v) { my $r = once { my $z = $v; if $z { $z * 2 } else { 9 } }; $r }; say run(4), run(5)»,
    "88\n";
shows Q«sub run { once { my $z = 5; return $z }; 7 }; say run; say run»,
    "5\n5\n";
shows Q«sub run { my $x = 1; once { my $x = 5; $x++ }; my &c = { $x++ }; c; c; $x }; say run; say run»,
    "3\n3\n";
shows Q«sub run { once { our $qq = 5; my $z = 2 }; $GLOBAL::qq // our $qq }; say run»,
    "5\n";
shows Q«sub run { once { my $z = 5; sub g { $z } ; g() } }; say run; say run»,
    "5\n5\n";
shows Q«sub run { once { my $z = 5; $_ = $z }; $_ }; $_ = 1; say run // "u"»,
    "ERR Null regex not allowed. Please use .comb if you wanted to produce a";
shows Q«sub run { my $r = try once { my $z = 5; die "x$z" }; $!.message }; say run»,
    "x5\n";
shows Q«use nqp; my sub f(--> str) { nqp::null_s }; say nqp::isnull_s(f)»,
    "1\n";
shows Q«use nqp; my sub f(str $x) { nqp::isnull_s($x) }; my $n := nqp::null_s; say f($n), f("a")»,
    "10\n";
shows Q«use nqp; my sub f(int $x) { $x }; say try f(nqp::null_s)»,
    "Nil\n";
shows Q«use nqp; my sub f(str $x) { $x }; say try f(Str)»,
    "Nil\n";
shows Q«use nqp; my sub f(str :$x) { nqp::isnull_s($x) }; say f(x => nqp::null_s)»,
    "1\n";
shows Q«use nqp; my class B { method m(str $x) { nqp::isnull_s($x) } }; say B.m(nqp::null_s)»,
    "1\n";
