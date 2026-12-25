use Test;

# An `EVAL` in the body of a class or role, in one of its methods, in an
# attribute's default or in a parameter's default uses the variables around the
# declaration (#23727, #23736). Each row is a program and what it prints.

my @rows =
    ｢my $t = 5; class B { my $z = 1; EVAL q[say $t] }｣
        => ｢5
｣,
    ｢my $t = 5; class B { my $z = 1; EVAL q[say $t; say $z] }｣
        => ｢5
1
｣,
    ｢my $t = 5; class B { my $z = 1; EVAL q[$t = $t + 1] }; say $t｣
        => ｢6
｣,
    ｢my $t = 5; class B { EVAL q[$t++] }; say $t｣
        => ｢6
｣,
    ｢my $t = 5; class B { my $z = 1; say $t; EVAL q[$t++] }; say $t｣
        => ｢5
6
｣,
    ｢my $t = 5; class B { my $z = 1; EVAL q[$t++]; $t }; say $t｣
        => ｢6
｣,
    ｢{ my $t = 5; class B { my $z = 1; EVAL q[$t++] }; say $t }｣
        => ｢6
｣,
    ｢my $t = 5; my class B { my $z = 1; EVAL q[$t++] }; say $t｣
        => ｢6
｣,
    ｢my $t = 5; package B { my $z = 1; EVAL q[$t++] }; say $t｣
        => ｢6
｣,
    ｢my $t = 5; class B { my $z = 1; my &c = { EVAL q[$t++] }; c }; say $t｣
        => ｢6
｣,
    ｢my $t = 5; class B { my $z = 1; my $c = "a"; EVAL q[$c ~= $t; say $c] }; say $t｣
        => ｢a5
5
｣,
    ｢my @s = 1, 2; class B { my $z = 3; EVAL q[say @s; @s.push(1)] }; say @s｣
        => ｢[1 2]
[1 2 1]
｣,
    ｢my %s; class B { my $z = 3; EVAL q[%s<a> = 1] }; say %s｣
        => ｢{a => 1}
｣,
    ｢my $t = 5; class B { has $.x = EVAL q[$t] }; say B.new.x｣
        => ｢5
｣,
    ｢my $t = 5; class B { has $.x = EVAL q[$t]; method m { $t } }; say B.new.x｣
        => ｢5
｣,
    ｢sub f { my $t = 5; my class B { has $.x = EVAL q[$t] }; B.new.x }; say f｣
        => ｢5
｣,
    ｢my $t = 5; class B { has @.x = EVAL(q[$t, 6]) }; say B.new.x｣
        => ｢[5 6]
｣,
    ｢my $t = 5; class B { method m($x = EVAL q[$t]) { $x } }; say B.m｣
        => ｢5
｣,
    ｢my $t = 5; class B { submethod BUILD { $t = EVAL q[$t + 1] } }; B.new; say $t｣
        => ｢6
｣,
    ｢my $t = 5; role R { has $.x = EVAL q[$t] }; class B does R {}; say B.new.x｣
        => ｢5
｣,
    ｢my $t = 5; role R { EVAL q[say $t] }; class B does R {}｣
        => ｢(Any)
｣,
    ｢my $t = 5; role R { my $z = 1; EVAL q[say $t] }; class B does R {}｣
        => ｢(Any)
｣,
    ｢my @s; role R { @s.push(1) }; class B does R { }; say @s｣
        => ｢[1]
｣,
    ｢my @s; role R { EVAL q[@s = 1, 2] }; class B does R { }; say @s｣
        => ｢[1 2]
｣,
    ｢my $t = 5; class B { my $z = 1; has $.x = EVAL q[$t + $z] }; say B.new.x｣
        => ｢6
｣,
    ｢my @s; role R { EVAL q[@s.push(1)] }; class B does R {}; say @s｣
        => ｢[1]
｣,
    ｢{ my $s; EVAL 'my role P { sub foo { 5 }; BEGIN $s = foo() }'; say $s }｣
        => ｢5
｣,
    ｢my $t = 5; sub m($x = EVAL q[$t]) { $x }; say m｣
        => ｢5
｣,
    ｢my $t = 5; sub f { sub m($x = EVAL q[$t]) { $x }; m }; say f｣
        => ｢5
｣,
    ｢my $t = 5; my $c = -> $x = EVAL(q[$t]) { $x }; say $c()｣
        => ｢5
｣,
    ｢my $t = 5; class B { method m($x where { EVAL q[$x == $t] }) { $x } }; say B.m(5)｣
        => ｢5
｣,
    ｢class B { my $z = 1; has $.x = EVAL q[$z] }; $_ = 3; say B.new.x｣
        => ｢1
｣,
    ｢class B { my $z = 1; method inc { $z++ }; has $.x = EVAL q[$z] }; B.inc; say B.new.x｣
        => ｢2
｣,
    ｢class B { has $.x = EVAL q[$z]; my $z = 1; }; say B.new.x｣
        => ｢1
｣,
    ｢role R { my $z = 1; has $.x = EVAL q[$z] }; class B does R {}; say B.new.x｣
        => ｢1
｣,
    ｢class B { my $z = 1; has $.x = { EVAL q[$z] }() }; say B.new.x｣
        => ｢1
｣,
    ｢multi m($x = EVAL q[$t]) { $x }; my $t = 5; say m｣
        => ｢5
｣,
    ｢my $t = 5; class B { multi method m($x = EVAL q[$t]) { $x } }; say B.m｣
        => ｢5
｣,
    ｢my $t = 5; class B { method m(:$x = EVAL q[$t]) { $x } }; say B.m｣
        => ｢5
｣,
    ｢class B { my @z = 1; has $.x = EVAL q[@z.elems] }; say B.new.x｣
        => ｢1
｣,
    ｢class B { our $z = 1; has $.x = EVAL q[$z] }; say B.new.x｣
        => ｢1
｣,
    ｢{ my $s; EVAL 'my role P { my sub foo { 5 }; BEGIN $s = foo() }'; say $s }｣
        => ｢5
｣,
    ｢my $s; my $c = { $s }; EVAL 'my role P { sub foo { 5 }; BEGIN $s = foo(); }'; say $s, $c()｣
        => ｢55
｣,
    ｢sub o { my $t = 5; my class B { method m($x = EVAL q[$t]) { $x } } }; say o().m｣
        => ｢5
｣,
    ｢sub o { my $t = 5; my class B { method m($x) { EVAL q[$t] } } }; say o().m(1)｣
        => ｢5
｣,
    ｢sub o { my $t = 5; my class B { method m($x = EVAL q[$t]) { $x } }; B.m }; say o()｣
        => ｢5
｣,
    ｢{ my $t = 5; class B { method m($x = EVAL q[$t]) { $x } } }; say B.m｣
        => ｢5
｣,
    ｢sub o { my $t = 5; my class B { method m { { EVAL q[$t] }() } } }; say o().m｣
        => ｢5
｣,
    ｢sub o { my $t = 5; my class B { method m($t) { EVAL q[$t] } } }; say o().m(7)｣
        => ｢7
｣,
    ｢sub o { my $t = 5; my class B { method m { my $t = 8; EVAL q[$t] } } }; say o().m｣
        => ｢8
｣,
    ｢sub o { my $t = 5; my class B { method m { EVAL q[$t++] } }; (B, { $t }) }; my ($b, $c) = o(); $b.m; say $c()｣
        => ｢6
｣,
    ｢sub o { my @t = 5, 6; my %h = :a; my class B { method m { EVAL q[@t, %h] } } }; say o().m｣
        => ｢([5 6] {a => True})
｣,
    ｢sub o { my $t = 5; role { method m { EVAL q[$t] } } }; say (4 but o()).m｣
        => ｢5
｣,
    ｢sub o { my $t = 5; my class B { has $.x = EVAL q[$t] } }; say o().new.x｣
        => ｢5
｣,
    ｢sub o { my $t = 5; my class B { submethod TWEAK { say EVAL q[$t] } } }; o().new｣
        => ｢5
｣,
    ｢class B { my &z = { 1 }; has $.x = EVAL q[z()] }; say B.new.x｣
        => ｢1
｣,
    ｢class B { my &z = { 1 }; has $.x = EVAL q[&z] }; say B.new.x.()｣
        => ｢1
｣,
    ｢class B { my &z = { 1 }; has $.x = EVAL q[&z = { 2 }; z()]; method m { z() } }; say B.new.x, B.m｣
        => ｢22
｣,
    ｢class B { my $z = 1; has $.x = EVAL q[$z++]; method m { $z } }; B.new; B.new; say B.m｣
        => ｢3
｣,
    ｢class B { my @z = 1; has $.x = EVAL q[@z.push(2); 3]; method m { @z } }; B.new; say B.m｣
        => ｢[1 2]
｣,
    ｢my $z = 9; class B { my $z = 1; has $.x = EVAL q[$z] }; say B.new.x, $z｣
        => ｢19
｣,
    ｢class A { my &z = { 1 }; has $.x = EVAL q[z()] }; class B is A { my &z = { 2 } }; say B.new.x｣
        => ｢1
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :out, :err;
    my $err = $proc.err.slurp(:close);
    is $proc.out.slurp(:close) ~ $err, .value, .key;
}
