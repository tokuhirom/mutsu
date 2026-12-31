use Test;
use MONKEY-SEE-NO-EVAL;

# Blocks of loops that bind their parameters, and the phasers in them (#25773).
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 81;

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

shows Q«my $n = 0; while $n < 3 -> $x, $y? { FIRST print "F"; NEXT print "N"; LAST print "L"; print $x; $n++ }»,
    "FTrueNTrueNTrueNL";
shows Q«my $n = 0; while $n < 3 -> *@x { FIRST print "F"; NEXT print "N"; LAST print "L"; print @x.elems; $n++ }»,
    "F1N1N1NL";
shows Q«my $n = 0; while $n < 3 -> $x { FIRST print "F"; NEXT print "N"; LAST print "L"; try $x = 5; print $x; $n++ }»,
    "FTrueNTrueNTrueNL";
shows Q«my $n = 0; while $n < 3 -> $x is copy { FIRST print "F"; NEXT print "N"; LAST print "L"; $x = 5; print $x; $n++ }»,
    "F5N5N5NL";
shows Q«my $n = 0; until $n >= 3 -> $x, $y? { FIRST print "F"; NEXT print "N"; LAST print "L"; print $x; $n++ }»,
    "FFalseNFalseNFalseNL";
shows Q«my $n = 3; while $n -> $x { LAST { say "L$x" }; print $x; $n-- }»,
    "321L1\n";
shows Q«my $n = 0; while $n < 3 -> $x, $y? { NEXT print "N"; $n++; next if $n == 1; last if $n == 2; print $n }»,
    "N";
shows Q«$_ = 7; try { for 1, "a" -> Int $_ { print $_ } }; say $_»,
    "17\n";
shows Q«$_ = 7; try { for 1, "a", 2 -> Int $_ { } }; print $_; for 1..2 { print $_ }; say $_»,
    "7127\n";
shows Q«given 3 -> $x is copy { $x = Nil; say $x }»,
    "(Mu)\n";
shows Q«given 3 -> $x is copy { say $x.VAR.default.raku }»,
    "Mu\n";
shows Q«if 3 -> $x is copy { $x = Nil; say $x }»,
    "(Mu)\n";
shows Q«sub f($x is copy) { $x = Nil; say $x }; f(3)»,
    "(Any)\n";
shows Q«-> $x is copy { $x = Nil; say $x }(3)»,
    "(Mu)\n";
shows Q«my int $q = 3; given $q -> int $x is rw { $x = 4 }; say $q»,
    "4\n";
shows Q«given 3 -> $x is rw { say $x }»,
    "ERR Parameter '\$x' expects a writable container (variable) as an argument,";
shows Q«my $*d = 1; given $*d -> $x is rw { $x = 5 }; say $*d»,
    "5\n";
shows Q«my $a = 1; given $a -> $x is rw { $x = 2; $x := 7 }; say $a»,
    "2\n";
shows Q«my @a = 1, 2; given @a[0] -> $x { say $x.VAR.^name }»,
    "Scalar\n";
shows Q«my @a = 1, 2; given @a[0] { say .VAR.^name }»,
    "Scalar\n";
shows Q«my @a = 1, 2; for @a -> $_ { say .VAR.^name; last }»,
    "Scalar\n";
shows Q«my @l = 1, 2; my $r = @l[0,1]; @l[0] = 5; say $r»,
    "(5 2)\n";
shows Q«my @l = 1, 2; sub f($v) { @l[0] = 5; say $v }; f(@l[0,1])»,
    "(5 2)\n";
shows Q«class O { has $.x is rw }; my @o = O.new(x=>1), O.new(x=>2); my $o = O.new; $o.x = @o.map(*.x); .x++ for @o; say $o.x»,
    "(2 3)\n";
shows Q«my @l = 1, 2, 3; @l[lazy 0..1] = 5, 6; say @l»,
    "[5 6 3]\n";
shows Q«my $n = 3; while $n { my $y = $n; LAST { say "L$y" }; print $y; $n-- }»,
    "321L1\n";
shows Q«my $n = 3; while $n -> $t { my $x := $t; LAST { say "L$x" }; print $x; $n-- }»,
    "321L1\n";
shows Q«my $n = 0; while $n < 3 -> $t { my $cap := (-> $x, $y? { \($x,$y) })($t); my $x := $cap[0]; my $y := $cap[1]; FIRST print "F"; NEXT print "N$x"; LAST print "L$x"; print $x, $y.raku; $n++ }»,
    "FTrueMuNTrueTrueMuNTrueTrueMuNTrueLTrue";
shows Q«my $n = 0; while $n < 3 -> $t { my $cap := (-> *@x { \(@x) })($t); my @x := $cap[0]; FIRST print "F"; NEXT print "N@x[]"; LAST print "L"; print @x.raku; $n++ }»,
    "F[Bool::True]NTrue[Bool::True]NTrue[Bool::True]NTrueL";
shows Q«my $n = 0; while $n < 3 -> $t { my $cap := (-> $x { \($x) })($t); my $x := $cap[0]; try $x = 5; say $x; $n++ }»,
    "True\nTrue\nTrue\n";
shows Q«my $n = 0; repeat { print "x"; NEXT print "N"; LAST print "L"; $n++ } while $n < 3 »,
    "xNxNxNL";
shows Q«my $n = 0; repeat while $n < 3 -> $x, $y? { FIRST print "F"; NEXT print "N"; LAST print "L"; print $x.raku; $n++ }»,
    "FMuNBool::TrueNBool::TrueNL";
shows Q«my $n = 0; repeat while $n < 3 -> *@x { FIRST print "F"; NEXT print "N"; LAST print "L"; print @x.raku; $n++ }»,
    "F[Any]N[Bool::True]N[Bool::True]NL";
shows Q«my $n = 0; while $n < 3 -> \a, \b = 7 { NEXT print "N"; LAST print a, b; print a, b; $n++ }»,
    "True7NTrue7NTrue7NTrue7";
shows Q«my $n = 0; while $n < 3 -> $a, $b = $a { NEXT print "N"; my $m = $n; my &c = { $a, $b, $m }; print c; $n++ }»,
    "True True 0NTrue True 1NTrue True 2N";
shows Q«my $n = 0; while $n < 3 -> $a is copy, $b? { NEXT print "N$a"; $a = $n; $n++ }»,
    "N0N1N2";
shows Q«my @l = 1, 2, 3; while @l -> @x, $y? { NEXT print "N"; print @x.elems; @l.shift }»,
    "3N2N1N";
shows Q«my $n = 3; while $n -> $x is rw, $y? { NEXT print "N"; $x--; print $x }»,
    "2N1N0N";
shows Q«my $n = 0; while $n++ < 3 -> $x, $y? { state $s = 0; $s++; NEXT print "N$s"; once print "o" }; say $n»,
    "oN1N2N34\n";
shows Q«my $n = 0; W: while $n < 3 -> $x, $y? { LAST print "L"; $n++; next W if $n == 1; last W if $n == 2; print $n }»,
    "L";
shows Q«my $n = 0; while $n < 3 -> $x, Int $y? { NEXT print "N"; print $y.raku; $n++ }»,
    "IntNIntNIntN";
shows Q«my $n = 0; while $n < 3 -> Int $x, $y? { NEXT print "N"; $n++ }»,
    "NNN";
shows Q«my $x = 9; my $n = 2; while $n { my $x := 5; LAST { print $x }; print $x; $n-- }; $x = 3; say $x»,
    "5553\n";
shows Q«my $x = 9; for 1..2 { my $x := 5; LAST { print $x }; print $x }; $x = 3; say $x»,
    "5553\n";
shows Q«if 3 -> $x is copy { say $x.VAR.default.raku; $x = Nil; say $x }»,
    "Mu\n(Mu)\n";
shows Q«with 3 -> $x is copy { say $x.VAR.default.raku; $x = Nil; say $x }»,
    "Mu\n(Mu)\n";
shows Q«given 3 -> $x is copy { say $x.VAR.default.raku; $x = Nil; say $x }»,
    "Mu\n(Mu)\n";
shows Q«given 3 -> Int $x is copy { say $x.VAR.default.raku; $x = Nil; say $x }»,
    "Int\n(Int)\n";
shows Q«my @r = (1,2).map(-> $x is copy { $x = Nil; $x }); say @r»,
    "[(Mu) (Mu)]\n";
shows Q«loop { my $x = 3; $x = Nil; say $x; last }»,
    "(Any)\n";
shows Q«$_ = 7; my $x = 8; try { for 1, "a" -> Int $x { print $x } }; say $_, $x»,
    "178\n";
shows Q«$_ = 7; try { for 1, 2 -> Int $_ where * < 2 { print $_ } }; say $_»,
    "17\n";
shows Q«$_ = 7; try { for 1, 2 { die if $_ == 2 } }; say $_»,
    "7\n";
shows Q«sub f { $_ = 7; try { for 1, "a" -> Int $_ { print $_ } }; say $_ }; f»,
    "17\n";
shows Q«my %h = a => 1; %h<a> = %h.pairs.Slip; say %h.elems»,
    "1\n";
shows Q«my $x = 7; try { for 1, "a" -> Int $x { print $x } }; say $x; $x = 8; say $x»,
    "17\n8\n";
shows Q«my $x = 7; try { for 1, 2 -> $x is rw { print $x } }; say $x; $x = 8; say $x»,
    "7\n8\n";
shows Q«my $x = 7; my $y = 6; try { for 1, 2, "a", 3 -> Int $x, $y { print $x, $y } }; say $x, $y; $x = 8; say $x»,
    "1276\n8\n";
shows Q«my $x = 7; my @a = 1, 2; try { for |@a, 3 -> $x is rw { print $x++ } }; say $x, @a; $x = 8; say $x»,
    "127[2 3]\n8\n";
shows Q«$_ = 7; try { for 1, "a" -> Int $_ { LAST print "L"; NEXT print "N"; print $_ } }; say $_»,
    "1N7\n";
shows Q«my @x = 9; try { for [1], 2 -> @x { print @x } }; say @x; @x = 3; say @x»,
    "1[9]\n[3]\n";
shows Q«for 1, "a" -> Int $x { print $x; CATCH { default { print "c" } } }»,
    "1ERR Type check failed in binding to parameter '\$x'; expected Int but got Str (\"a\")";
shows Q«sub f { for 1, "a" -> Int $x { print $x }; CATCH { default { print .^name } } }; f; say 5»,
    "1X::TypeCheck::Binding::Parameter5\n";
shows Q«for ^2 { my $x = 7; try { for 1, "a" -> Int $x { print $x } }; print $x }»,
    "1717";
shows Q«my $x = 7; try { for 1, 2 -> $x is rw, $y { print $x } }; say $x»,
    "7\n";
shows Q«$_ = 7; for 1, "a" -> Int $_ { print $_; CATCH { default { } } }; say $_»,
    "1ERR Type check failed in binding to parameter '\$_'; expected Int but got Str (\"a\")";
shows Q«my $x = 9; for 1..2 { my $x := 5; LAST { print $x } }; say $x»,
    "59\n";
shows Q«my $x = 9; my $n = 2; while $n-- { my $x := 5; LAST { print $x } }; say $x»,
    "59\n";
shows Q«sub f { my $x = 9; for 1..2 { my $x := $_; LAST { print $x } }; say $x }; f»,
    "29\n";
shows Q«my $x = 9; for 1..2 { my $x := 5; NEXT { print $x } }; say $x»,
    "559\n";
shows Q«my $x = 9; for 1..2 { my $x = 5; LAST { print $x } }; say $x»,
    "59\n";
shows Q«sub f { my $x = 9; my $n = 2; while $n-- { my $x := $n; LAST { print $x }; { $x } }; say $x }; f»,
    "-19\n";
shows Q«my $x = 9; loop (my $i = 0; $i < 2; $i++) { my $x := $i; LAST { print $x } }; say $x»,
    "29\n";
shows Q«my $x = 9; for 1..2 { my $x := $_ + 1; LAST { print $x } }; say $x»,
    "39\n";
shows Q«for 1..2 { my $x := $_; LAST { print $x; $x = 3; CATCH { default { print .^name } } } }; say 1»,
    "2X::AdHoc1\n";
shows Q«my @a = 1, 2; for @a { my $x := $_; LAST { $x = 7 } }; say @a»,
    "[1 7]\n";
shows Q«my @a = 1, 2; for ^2 { my $x := @a[$_]; LAST { $x = 7 } }; say @a»,
    "[1 7]\n";
shows Q«my $x = 9; for 1..2 { my $x := 5; LAST { print $x } }; $x = 4; say $x»,
    "54\n";
shows Q«my $x = 9; for 1..2 { my $x := 5; LAST { my $f = { $x }; print $f() } }; $x = 4; say $x»,
    "54\n";
shows Q«for 1..2 { my &x := { 5 }; LAST { print x() } }; say 1»,
    "51\n";
shows Q«for 1..2 { my ($x, $y) := (5, $_); LAST { print $x, $y } }; say 1»,
    "521\n";
