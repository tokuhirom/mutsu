use Test;
use MONKEY-SEE-NO-EVAL;

# binds, temp and set_value beside variables of the same name
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 55;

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

shows Q«my class K { has int $.a is rw }; my @a = 1, 2; my $o = K.new; K.^attributes[0].set_value($o, @a[0]); $o.a = 9; say @a, $o.a»,
    "[1 2]9\n";
shows Q«my class K { has num $.a is rw }; my @a = 1e0, 2e0; my $o = K.new; K.^attributes[0].set_value($o, @a[0]); $o.a = 9e0; say @a, $o.a»,
    "[1 2]9\n";
shows Q«my class K { has str $.a is rw }; my @a = <a b>; @a[0] = "z"; my $o = K.new; K.^attributes[0].set_value($o, @a[0]); $o.a = "q"; say @a, $o.a»,
    "[z b]q\n";
shows Q«my class K { has int $.a is rw }; my @a = 1, 2; my $o = K.new; K.^attributes[0].set_value($o, @a[5]); say $o.a»,
    "ERR Cannot unbox a type object (Any) to int.";
shows Q«my class K { has num $.a is rw }; my @a = 1, 2; my $o = K.new; K.^attributes[0].set_value($o, @a[5]); say $o.a»,
    "ERR Cannot unbox a type object (Any) to a num.";
shows Q«my class K { has str $.a is rw }; my @a = 1, 2; my $o = K.new; K.^attributes[0].set_value($o, @a[5]); say $o.a»,
    "ERR Cannot unbox a type object (Any) to a str.";
shows Q«my class K { has int $.a is rw }; my %a = :b(3); my $o = K.new; K.^attributes[0].set_value($o, %a<b>); $o.a = 9; say %a, $o.a»,
    "\{b => 3}9\n";
shows Q«my class K { has int $.a is rw }; my $v = 3; my $o = K.new; K.^attributes[0].set_value($o, $v); $o.a = 9; say $v, $o.a»,
    "39\n";
shows Q«my class K { has str $.a is rw }; my $v = "x"; my $o = K.new; K.^attributes[0].set_value($o, $v); $o.a = "9"; say $v, $o.a»,
    "x9\n";
shows Q«my class K { has num $.a is rw }; my $o = K.new; K.^attributes[0].set_value($o, 3); say $o.a.raku»,
    "ERR This type cannot unbox to a native number: P6opaque, Int";
shows Q«my class K { has str $.a is rw }; my $o = K.new; K.^attributes[0].set_value($o, 3); say $o.a.raku»,
    "ERR This type cannot unbox to a native string: P6opaque, Int";
shows Q«my class K { has int $.a is rw }; my $o = K.new; K.^attributes[0].set_value($o, "3"); say $o.a.raku»,
    "ERR This type cannot unbox to a native integer: P6opaque, Str";
shows Q«my class K { has int8 $.a is rw }; my @a = 200, 2; my $o = K.new; K.^attributes[0].set_value($o, @a[0]); say $o.a; $o.a = 5; say @a»,
    "-56\n[200 2]\n";
shows Q«my class K { has int $.a is rw }; my @a = 1, 2; my $o = K.new; try K.^attributes[0].set_value($o, @a[5]); say $!.message; say @a»,
    "Cannot unbox a type object (Any) to int.\n[1 2]\n";
shows Q«my $y = 20; my sub run { state $x = 1; once { my $x; $x := $y; temp $x = 90 }; $x++; $x }; run; run; say $y»,
    "20\n";
shows Q«my $y = 20; my sub run { my $x = 1; once { my $x; $x := $y; temp $x = 90 }; $x++; $x }; run; run; say $y»,
    "20\n";
shows Q«my $y = 20; my sub run { my $x = 1; once { my $x; $x := $y; let $x = 90; Nil }; $x++; $x }; say run; say run; say $y»,
    "2\n2\n20\n";
shows Q«my $y = 20; my sub run { my $x = 1; once { my $x; $x := $y; temp $x; $x = 5 }; $x++; $x }; say run; say run; say $y»,
    "2\n2\n20\n";
shows Q«my $y = 20; my sub run { my $x = 1; { my $x; $x := $y; temp $x = 90 }; $x++; $x }; run; run; say $y»,
    "20\n";
shows Q«my $y = 20; my $q = 40; my sub run($n) { my $x = 1; $n.map({ my $x; $x := $y; { my $x; $x := $q; $x++ } }); $x++; $x }; say run(1), " $y $q"»,
    "2 20 41\n";
shows Q«my $y = 20; my $q = 40; my sub run($n) { my $x = 1; $n.map({ my $x; $x := $y; if 1 { my $x; $x := $q; $x++ } }); $x++; $x }; say run(1), " $y $q"»,
    "2 20 41\n";
shows Q«my $y = 20; my $q = 40; my sub run($n) { my $x = 1; $n.map({ my $x; $x := $y; { my $x; $x := $q; $x++ }; $x++ }); $x++; $x }; say run(1), " $y $q"»,
    "2 21 41\n";
shows Q«my $y = 20; my $q = 40; my sub run($n) { my $x = 1; for 1..$n { my $x; $x := $y; { my $x; $x := $q; $x++ } }; $x++; $x }; say run(2), " $y $q"»,
    "2 20 42\n";
shows Q«my $y = 20; my $q = 40; my sub run($n) { my $x = 1; my &c = { my $x; $x := $y; { my $x; $x := $q; $x++ } }; c; c; $x++; $x }; say run(1), " $y $q"»,
    "2 20 42\n";
shows Q«my $y = 20; my $q = 40; my sub run($n) { my $x = 1; (^$n).grep({ my $x; $x := $y; { my $x; $x := $q; $x++ }; 1 }); $x++; $x }; say run(2), " $y $q"»,
    "2 20 42\n";
shows Q«my $y = 20; my $q = 40; my sub run($n) { my $x = 1; $n.map({ my $x; $x := $y; { my $x; $x := $q; { my $x; $x := $y; $x++ } } }); $x++; $x }; say run(1), " $y $q"»,
    "2 21 40\n";
shows Q«my $y = 20; my sub run($n) { my $x = 1; $n.map({ my $x; $x := $y; { my $x = 3; $x++ } }); $x++; $x }; say run(1), " $y"»,
    "2 20\n";
shows Q«my $y = 20; my $q = 40; my sub run($n) { my $x = 1; $n.map({ { my $x; $x := $q; $x++ } }); $x++; $x }; say run(1), " $y $q"»,
    "2 20 41\n";
shows Q«my $y = 20; my $q = 40; my sub run($n) { my $x = 1; my $z = $n.map({ my $x; $x := $y; { my $x; $x := $q; $x++ } }).eager; $x++; $x }; say run(1), run(2), " $y $q"»,
    "22 20 42\n";
shows Q«my $x = 1; once { temp $x = 5 }; say $x»,
    "1\n";
shows Q«my sub h { my $x = 1; my $v = once { temp $x = 5; $x + 1 }; say $x, $v }; h»,
    "16\n";
shows Q«my sub h { my $x = 1; my $v = once { let $x = 5; Nil }; say $x, $v.raku }; h»,
    "1Any\n";
shows Q«my sub h { my $x = 1; my $v = once { let $x = 5; 7 }; say $x, $v.raku }; h»,
    "57\n";
shows Q«my @a = 1, 2; once { temp @a[0] = 5; say @a }; say @a»,
    "[5 2]\n[1 2]\n";
shows Q«my $x = 1; for ^3 { once { temp $x = 5; say $x }; say $x }»,
    "5\n1\n1\n1\n";
shows Q«my $x = 1; my sub f { once { temp $x = 5; return $x }; $x }; say f, f, $x»,
    "551\n";
shows Q«my sub h { my $*d = 1; my sub g { $*d }; once { temp $*d = 5; say g }; say g }; h»,
    "5\n1\n";
shows Q«my $x = 1; for ^3 { once { temp $x = 5; next }; say $x }»,
    "";
shows Q«my sub r { my $x = 1; (1,).map({ my $x = 5; { my $x = 7 }; $x++ }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; my $y = 3; (1,).map({ my $x := $y; { my $x = 7 }; $x++ }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; my $y = 3; (1,).map({ my $x := $y; { my $x := $y }; $x++ }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; my $y = 3; (1,).map({ my $x := $y; { my $x := $y }; $x }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; my $y = 3; (1,).map({ my $x := $y; { my $x := $y }; 1 }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; my $y = 3; (1,).map({ my $x = 4; { my $x := $y }; $x++ }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; (1,).map({ { my $x = 7 }; my $x = 5; $x++ }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; (1,).map({ { my $x = 7 }; $x++; my $y = 5; $x++ }); say $x }; r»,
    "3\n";
shows Q«my sub r { my $x = 1; (1,).map(-> $x is copy { { my $x = 7 }; $x++ }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; my &f = { my $x = 5; { my $x = 7 }; $x++; $x }; say f, f, $x }; r»,
    "661\n";
shows Q«my sub r { my @x = 1; (1,).map({ my @x = 5; { my @x = 7 }; @x.push(3) }); say @x }; r»,
    "[1]\n";
shows Q«my sub r { my $x = 1; (1,).map({ state $x = 5; { my $x = 7 }; $x++ }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; (1,).map({ if 1 { my $x = 5; { my $x = 7 }; $x++ } }); say $x }; r»,
    "1\n";
shows Q«my sub r { my $x = 1; (1,).map({ { my $x = 7; $x++ }; $x++ }); say $x }; r»,
    "2\n";
shows Q«my sub r { my $x = 1; my @g = gather { my $x = 5; { my $x = 7 }; $x++; take $x }; say $x, @g }; r»,
    "1[6]\n";
shows Q«my sub r { my $x = 1; for ^2 { my $x = 5; { my $x = 7 }; $x++ }; say $x }; r»,
    "1\n";
shows Q«my sub b($v is rw) { $v++ }; my sub r { my $x = 1; (1,).map({ my $x = 5; { my $x = 7 }; b($x) }); say $x }; r»,
    "1\n";
