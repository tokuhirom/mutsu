use Test;
use MONKEY-SEE-NO-EVAL;

# Declarations behind `try` and `do`, a declaration bound to a bind, and terms and `my multi` families that hide an outer one.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 90;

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

shows Q«my $x; sub fo(\e) { my &c = { { my \e = 7 }; e<a> = 9; e }; say c() }; fo($x); say $x»,
    "\{a => 9}\n\{a => 9}\n";
shows Q«my $x; sub fo(\e) { my &c = { { my \e = 7 }; e[1] = 9; e }; say c() }; fo($x); say $x»,
    "[(Any) 9]\n[(Any) 9]\n";
shows Q«my $x; sub fo(\e) { my &c = { e<a> = 9; e }; say c() }; fo($x); say $x»,
    "\{a => 9}\n\{a => 9}\n";
shows Q«my $x; sub fo(\e) { e<a> = 9; say e }; fo($x); say $x»,
    "\{a => 9}\n\{a => 9}\n";
shows Q«sub fo(\e) { sub c { { my \e = 7 }; temp e = 9; e }; say try c(); say e }; fo(5)»,
    "Nil\n5\n";
shows Q«sub fo(\e) { sub c { temp e = 9; e }; say try c(); say e }; fo(5)»,
    "Nil\n5\n";
shows Q«my \e = 5; { try my \e = 9; say e; say EVAL q[e] }; say e»,
    "9\n9\n5\n";
shows Q«my $e = 5; { try my $e = 9; say $e; say EVAL q[$e] }; say $e»,
    "9\n9\n5\n";
shows Q«my $e = 5; { try my $e = 9; say $e; my &c = { $e }; say c() }; say $e»,
    "9\n9\n5\n";
shows Q«my $e = 5; { do my $e = 9; say $e; say EVAL q[$e] }; say $e»,
    "9\n9\n5\n";
shows Q«my @a = 1, 2; sub fo(\e) { sub c { e++; e }; say c() }; fo(@a[1]); say @a»,
    "3\n[1 3]\n";
shows Q«my @a = 1, 2; sub fo(\e) { sub c { ++e; e }; say c() }; fo(@a[1]); say @a»,
    "3\n[1 3]\n";
shows Q«my $y; my $v; my \b = ($v := $y); b = 4; say $y»,
    "4\n";
shows Q«my $y; my \b = (my $v := $y); $v = 8; say b; b = 4; say $y»,
    "8\n4\n";
shows Q«my $y = 1; my \b = (my $v := $y); $v = 8; say b; b = 4; say $y»,
    "8\n4\n";
shows Q«my $y; my $v; my \b := ($v := $y); b = 4; say $y»,
    "4\n";
shows Q«my $y; my $v; my $b := ($v := $y); $b = 4; say $y»,
    "4\n";
shows Q«my $y; my $v; sub f(\b) { b = 4 }; f($v := $y); say $y»,
    "4\n";
shows Q«my $y; sub f(\b) { b = 4 }; f(my $v := $y); say $y»,
    "4\n";
shows Q«sub outer { multi k(Rat $q) { "rat" }; sub inner($v) { my multi k(Int $q) { "A" }; my multi k(Str $q) { 'B' }; k($v | 'a').raku }; say inner(1) }; outer()»,
    "any(\"A\", \"B\")\n";
shows Q«my $e = 5; { try my ($e, $f) = 9, 8; say $e, $f }; say $e»,
    "98\n5\n";
shows Q«my @a = 5; { try my @a = 9, 8; say @a; my &c = { @a }; say c() }; say @a»,
    "[9 8]\n[9 8]\n[5]\n";
shows Q«my $e = 5; { try my $e = die "x"; say $e; say $!.message }; say $e»,
    "(Any)\nx\n5\n";
shows Q«my $e = 5; for 1..2 { try my $e = $_; say $e }; say $e»,
    "1\n2\n5\n";
shows Q«my $e = 5; for 1..2 { try my $e; say $e; $e = 3 }; say $e»,
    "(Any)\n(Any)\n5\n";
shows Q«sub f { my $e = 5; if 1 { try my $e = 9; say $e }; $e }; say f()»,
    "9\n5\n";
shows Q«sub f { try my $e = 9; $e }; say f()»,
    "9\n";
shows Q«sub f { my $z = try my $e = 9; $z + $e }; say f()»,
    "18\n";
shows Q«my $e = 5; { try (my $e = 9); say $e }; say $e»,
    "9\n5\n";
shows Q«my $e = 5; { try { my $e = 9 }; say $e }; say $e»,
    "5\n5\n";
shows Q«my $e = 5; { try state $e = 9; say $e }; say $e»,
    "9\n5\n";
shows Q«{ try my Int $e = "x"; say $e; say $!.^name }»,
    "(Int)\nX::TypeCheck::Assignment\n";
shows Q«{ try my sub g { 7 }; say g() }; say try EVAL 'g()'»,
    "7\nNil\n";
shows Q«sub g { 1 }; { try my sub g { 7 }; say g() }; say g()»,
    "7\n1\n";
shows Q«{ try my class A { method x { 4 } }; say A.x }»,
    "4\n";
shows Q«{ try constant Q = 4; say Q }»,
    "4\n";
shows Q«my class A { method x { 1 } }; { try my class A { method x { 4 } }; say A.x }; say A.x»,
    "4\n1\n";
shows Q«my $*d = 1; { try my $*d = 2; say $*d }; say $*d»,
    "2\n1\n";
shows Q«"abc" ~~ /b/; try "xyz" ~~ /y/; say $/»,
    "｢y｣\n";
shows Q«"abc" ~~ /b/; try { "xyz" ~~ /y/ }; say $/»,
    "｢y｣\n";
shows Q«my $x = 1; try $x = 5; say $x; try $x.foo; say $!.^name»,
    "5\nX::Method::NotFound\n";
shows Q«sub f { my $e = 1; { quietly my $e = 2; say $e }; $e }; say f()»,
    "2\n1\n";
shows Q«{ my @r; for 1..3 { try my $q = $_ * 2; @r.push({ $q }) }; say @r>>.() }»,
    "[2 4 6]\n";
shows Q«my $e = 5; { my $r = try my \e = 9; say e; say $r }; say $e»,
    "9\n9\n5\n";
shows Q«{ try my $e = die "x"; say $e }»,
    "(Any)\n";
shows Q«{ try my @e = die "x"; say @e; try my %h = die "x"; say %h }»,
    "[]\n\{}\n";
shows Q«my @e = 5; { try my @e = die "x"; say @e }; say @e»,
    "[]\n[5]\n";
shows Q«for 1..2 { try my $e = $_ == 1 ?? 4 !! die "x"; say $e }»,
    "4\n(Any)\n";
shows Q«my $e = 5; for 1..2 { try my $e = $_ == 1 ?? 4 !! die "x"; say $e }»,
    "4\n(Any)\n";
shows Q«sub f($n) { try my $e = $n ?? 4 !! die "x"; $e }; say f(1); say f(0)»,
    "4\n(Any)\n";
shows Q«my $e = 5; { do my ($e, $f) = 9, 8; say $e, $f }; say $e»,
    "98\n5\n";
shows Q«my $e = 5; { my $z = do my ($e, $f) = 9, 8; say $e, $f, $z }; say $e»,
    "98(9 8)\n5\n";
shows Q«my $e = 5; { my ($e, $f) = 9, 8; say $e, $f }; say $e»,
    "98\n5\n";
shows Q«{ try my ($e, $f) = 9, 8; say $e, $f }»,
    "98\n";
shows Q«{ try my ($e, $f) = die 3; say $e, $f }»,
    "(Any)(Any)\n";
shows Q«my $e = 5; { try my ($e, @f) = 9, 8; say $e, @f; my &c = { $e }; say c() }; say $e»,
    "9[8]\n9\n5\n";
shows Q«my $y = 1; my $v; sub f(\x) { x = 7 }; f(($v := $y)); say $y»,
    "7\n";
shows Q«my $y = 1; my $v; my @r := [($v := $y),]; $y = 3; say @r»,
    "[1]\n";
shows Q«my $y = 1; my $v; my $c := ($v := $y); $y = 3; say $c»,
    "3\n";
shows Q«my $y = 1; my $v; my $c := $v := $y; $y = 3; say $c»,
    "3\n";
shows Q«my $y = 1; my $v; my $c = ($v := $y); $y = 3; say $c»,
    "1\n";
shows Q«my $y = 1; my $v; for ($v := $y) { $_ = 4 }; say $y»,
    "4\n";
shows Q«my $y = 1; my $v; my \c = $v := $y; $y = 3; say c»,
    "3\n";
shows Q«my @a = 1, 2; my $v; my \c = ($v := @a[0]); c = 8; say @a»,
    "[8 2]\n";
shows Q«my @a = 1, 2; my \c = (my $v := @a[0]); c = 8; say @a, $v»,
    "[8 2]8\n";
shows Q«my @a = 1, 2; my \c = (my @v := @a); c[0] = 8; say @a, @v»,
    "[8 2][8 2]\n";
shows Q«my \c = (my $v := 5); say c; try c = 6; say $!.^name; say c»,
    "5\nX::Assignment::RO\n5\n";
shows Q«my $x = [1, 2]; sub fo(\e) { my &c = { { my \e = 7 }; e[1] = 9; e }; say c() }; fo($x); say $x»,
    "[1 9]\n[1 9]\n";
shows Q«my $x; sub fo(\e) { my &c = { { my \e = 7 }; e = 9; e }; say c() }; fo($x); say $x»,
    "9\n9\n";
shows Q«my $x; sub fo(\e) { my &c = { { my \e = 7 }; e<a><b> = 9; e }; say c() }; fo($x); say $x»,
    "\{a => \{b => 9}}\n\{a => \{b => 9}}\n";
shows Q«my $x; sub fo(\e) { my &c = { { my \e = 7 }; e.push(3); e }; say c() }; fo($x); say $x»,
    "[3]\n[3]\n";
shows Q«my $x; sub fo(\e) { { my \e = 7 }; e<a> = 9; e }; say fo($x); say $x»,
    "\{a => 9}\n\{a => 9}\n";
shows Q«my $x; my \e = $x; { my &c = { { my \e = 7 }; e<a> = 9; e }; say c() }; say $x»,
    "\{a => 9}\n\{a => 9}\n";
shows Q«my @a; sub fo(\e) { my &c = { { my \e = 7 }; e[2] = 9; e }; say c() }; fo(@a); say @a»,
    "[(Any) (Any) 9]\n[(Any) (Any) 9]\n";
shows Q«my $y = 1; my $v; $v := $y; my $c := $v; $y = 3; say $c»,
    "3\n";
shows Q«my $y = 1; my $v; $v := $y; my \c = $v; $y = 3; say c»,
    "3\n";
shows Q«my $y = 1; my $v; $v := $y; my \c = $v; c = 3; say $y»,
    "3\n";
shows Q«my $y = 1; my $v; $v := $y; my $c := $v; $c = 3; say $y»,
    "3\n";
shows Q«my $y = 1; my $v = 2; ($v := $y); my \c = $v; c = 3; say $y»,
    "3\n";
shows Q«{ try my Int $e = 4; $e = 5; say $e; try $e = "x"; say $! ~~ X::TypeCheck::Assignment }»,
    "5\nTrue\n";
shows Q«my $e = 3; { try my $e = $e; say $e }»,
    "ERR Cannot use variable \$e in declaration to initialize itself";
shows Q«my $e = 5; { my $r = (try my $e = 9); $r = 1; say $e, $r }»,
    "91\n";
shows Q«my $e = 5; { try my $e = fail "x"; say $e.^name }»,
    "Any\n";
shows Q«my $e = 5; { try my Array $e .= new(1, 2); say $e }»,
    "[1 2]\n";
shows Q«{ try my ($e) = die; say $e }»,
    "(Any)\n";
shows Q«sub f { try my $x = 5; my &c = { $x++ }; c(); c(); $x }; say f(), f()»,
    "77\n";
shows Q«my @c; for 1..3 { try my $x = $_; @c.push: { $x } }; say @c.map({ $_() })»,
    "(1 2 3)\n";
shows Q«{ try my int $x = 5; say $x }»,
    "5\n";
shows Q«{ try my $x = 5 if 1; say $x }»,
    "5\n";
shows Q«{ my $x = 1; try my $x = 5; say $x }»,
    "5\n";
