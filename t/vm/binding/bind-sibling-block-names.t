use Test;
use MONKEY-SEE-NO-EVAL;

# A bound scalar beside variables of its name in sibling blocks
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 45;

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

shows Q«$_=5; say (once { when 5 { 8 } })»,
    "8\n";
shows Q«$_=5; react { when 5 { say 1 } ; say 2}; say 3»,
    "1\n3\n";
shows Q«given 5 { react { when 5 { say 1 } ; say 2}; say 3 }»,
    "1\n3\n";
shows Q«given 5 { say (once { when 5 { 8 } }); say 3 }»,
    "8\n3\n";
shows Q«$_=5; react { whenever Supply.from-list(1,2) { say $_; succeed; when 9 {} } }; say 3»,
    "1\n2\n3\n";
shows Q«$_=5; react { whenever Supply.from-list(1,2) { when 1 { say "a" }; say $_} }; say 3»,
    "a\n2\n3\n";
shows Q«$_=5; react { my $*q = 1; when 5 { say 1 } ; say 2}; say 3»,
    "1\n3\n";
shows Q«$_=5; react { whenever Supply.from-list(1,2) { say $_ }; when 5 { say "w" }; say "no" }; say 3»,
    "w\n1\n2\n3\n";
shows Q«sub f { once { when 5 { succeed 6 }; 9 } }; $_ = 5; say f; $_ = 7; say f»,
    "9\n9\n";
shows Q«$_ = 5; for ^2 { say once { when 0 { 6 }; 9 } }»,
    "6\n6\n";
shows Q«my Int $x is default(7) = 1; for 1 { my $x; my $w = $_; $x := $w }; $x = "l"; say $x»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"l\")";
shows Q«my Int $x = 1; for 1 { my $x; my $w = $_; $x := $w }; $x = "l"; say $x»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"l\")";
shows Q«my Int $x = 1; for 1 { my $x; my $w = $_; $x := $w }; say $x.VAR.of; say $x.VAR.name; say $x»,
    "(Int)\n\$x\n1\n";
shows Q«my Int $x is default(7) = 1; for 1 { my $x; my $w = $_; $x := $w }; $x = Nil; say $x; say $x.VAR.default»,
    "7\n7\n";
shows Q«my Int $x is default(7) = 1; { my $x; my $w = 3; $x := $w }; $x = "l"; say $x»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"l\")";
shows Q«my Int $x = 1; { my $x; my $w = 3; $x := $w }; say $x.VAR.of; $x = "l"; say $x»,
    "(Int)\nERR Type check failed in assignment to \$x; expected Int but got Str (\"l\")";
shows Q«my Int $x = 1; { my $x; my $w = 3; $x := $w; $x = "a"; say $x }; say $x.VAR.of; say $x»,
    "a\n(Int)\n1\n";
shows Q«my Int $x = 1; if 1 { my $x; my Str $w = "3"; $x := $w; say $x.VAR.of }; say $x.VAR.of; $x = "q"»,
    "(Str)\n(Int)\nERR Type check failed in assignment to \$x; expected Int but got Str (\"q\")";
shows Q«my Int $x = 1; sub f { my $x; my $w = 3; $x := $w; $x = "p"; $x }; say f; $x = "l"; say $x»,
    "p\nERR Type check failed in assignment to \$x; expected Int but got Str (\"l\")";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " } }; f; f»,
    "30 30 30 30 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " } }; f; f»,
    "30 30 ";
shows Q«my $o = 30; sub f { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; f; f»,
    "30 30 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; print $x, " " }; { state $x = 2; $x := $o; print $x, " " } }; f; f»,
    "30 30 30 30 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { temp $x = 90; print $x, " " }; print $x, " " }; { state $x = 3; $x := $o; { let $x = 90; False }; print $x, " " } }; f; f; f; say $o»,
    "90 30 90 90 90 90 90 90 90 90\n";
shows Q«my $o = 30; sub f { { my $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; { my $x = 2; $x := $o; { temp $x = 90 }; print $x, " " } }; f; f»,
    "30 30 30 30 ";
shows Q«my $o = 30; { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }»,
    "30 30 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; { state $y = 2; $y := $o; { temp $y = 90 }; print $y, " " } }; f; f»,
    "30 30 30 30 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; print $x, " " }; { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " } }; f; f»,
    "30 30 30 30 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; { state $x = 2; $x := $o; print $x, " " } }; f; f»,
    "30 30 30 30 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; { state $x = 5; print $x, " " } }; f; f»,
    "30 5 30 5 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; { my $x = 5; print $x, " " } }; f; f»,
    "30 5 30 5 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; { my $x = 5; $x := $o; { temp $x = 7; print $x, " " }; print $x, " " } }; f; f; say $o»,
    "30 7 30 30 7 30 30\n";
shows Q«my $o = 30; sub f { { my $x = 2; $x := $o; { temp $x = 90 }; print $x, " " }; { state $x = 5; $x := $o; { temp $x = 7; print $x, " " }; print $x, " " } }; f; f; say $o»,
    "30 7 30 30 7 30 30\n";
shows Q«my $o = 30; sub f { { state $x = 2; { temp $x = 90 }; print $x, " " }; { state $x = 5; { temp $x = 7 }; print $x++, " " } }; f; f; f»,
    "2 5 2 5 2 5 ";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; $x = 4; print $x, " " }; { state $x = 5; $x := $o; { temp $x = 7 }; print $x++, " " } }; f; f; f; say $o»,
    "4 4 4 4 4 4 5\n";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { my $z = 1 }; }; { state $q = 3; $q := $o; say "c", $q } }; for ^4 {f}; say $o»,
    "c30\nc30\nc30\nc30\n30\n";
shows Q«my $o = 30; my $p = 40; sub f { { state $x = 2; $x := $o; { my $z = 1 }; }; { state $x = 3; $x := $p; { my $z = 1 }; print $x; $x++ } }; for ^4 {f}; say $o, $p»,
    "404142433044\n";
shows Q«my $o = 30; sub f { { state $x = 2; $x := $o; { temp $x = 90 }; }; { state $x = 3; $x := $o; print $x; } }; for ^4 {f}; say $o»,
    "3030303030\n";
shows Q«my $o = 30; sub f { state $x = 2; $x := $o; { $x++ }; { $x = $x + 1; }; print $x, " " }; for ^4 {f}; say $o»,
    "32 34 36 38 38\n";
shows Q«my $o = 30; sub f { for ^2 { state $x = 2; $x := $o; { $x++ }; print $x, " " }; { state $y = 5; print $y; $y := $o; { $y++ } } }; for ^4 {f}; say $o»,
    "31 32 534 35 537 38 540 41 542\n";
shows Q«my $o = 30; { state $x = 2; $x := $o; { $x = 5 }; say $x }; { state $x = 9; { say $x }; $x := $o; { my $z = $x; say $z } }; say $o»,
    "5\n9\n5\n5\n";
shows Q«my @o = 1,2; sub f { { state @x = 3; @x := @o; { my $z = 1 }; @x.push(9) }; { state @q = 3; @q := @o; { my $z = 1 }; print @q } }; for ^4 {f}; say @o»,
    "1 2 91 2 9 91 2 9 9 91 2 9 9 9 9[1 2 9 9 9 9]\n";
shows Q«my $o = 30; sub f { { state Int $x = 2; $x := $o; { $x++ }; }; { state Int $q = 3; $q := $o; say "c", $q } }; for ^4 {f}; say $o»,
    "c31\nc32\nc33\nc34\n34\n";
shows Q«sub f($o is rw) { { state $x = 2; $x := $o; { $x++ }; }; { state $q = 3; $q := $o; { $q++ }; print $q, " " } }; my $n = 1; for ^4 {f($n)}; say $n»,
    "3 5 7 9 9\n";
shows Q«sub f($o) { { state $x = 2; $x := $o; { my $z = 1 }; }; { state $q = 3; $q := $o; { my $z = 1 }; print $q, " " } }; for ^4 {f($_)}; say ""»,
    "0 1 2 3 \n";
