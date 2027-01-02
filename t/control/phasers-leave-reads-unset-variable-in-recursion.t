use MONKEY;
use Test;
# A LEAVE of a routine whose initializer threw reads the variable of its own activation (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my @r; sub g($n) { die "x" if $n; -> { @r.push: "L$n" } }; sub f($n) { my &l = g($n); LEAVE { if &l.defined { l() } else { @r.push: "u$n" } }; try f($n+1) if $n < 1; 5 }; f(0); say @r｣,
    Q｢my @r; sub g($n) { die "x" if $n; $n + 10 }; sub f($n) { my $l = g($n); LEAVE { @r.push: $l.raku }; try f($n+1) if $n < 1; 5 }; f(0); say @r｣,
    Q｢my @r; sub g($n) { die "x" if $n; $n + 10 }; sub f($n) { my @l = g($n); LEAVE { @r.push: @l.raku }; try f($n+1) if $n < 1; 5 }; f(0); say @r｣,
    Q｢my @r; my class A { method !g($n) { die "x" if $n; -> { @r.push: "L$n" } }; method f($n) { my &l = self!g($n); LEAVE { if &l.defined { l() } else { @r.push: "u$n" } }; try self.f($n+1) if $n < 1; 5 } }; A.f(0); say @r｣,
    Q｢my @r; my class A { method !g($n) { die "x" if $n; -> { @r.push: "L$n" } }; method f($n) { my &l = self!g($n); my &k; my &d = -> { &k.defined; self!g(1) }; LEAVE { if &l.defined { LEAVE l(); if 0 { } elsif &k.defined { k() } } else { @r.push: "u$n" } }; my &c = -> { &k = -> { @r.push: "k$n" } }; c(); try self.f($n+1) if $n < 1; &d } }; A.f(0); say @r｣,
    Q｢my @r; my role A { method !g($n) { die "x" if $n; -> { @r.push: "L$n" } }; method !f($n) { my &l = self!g($n); my &k; my &d = -> { &k.defined; self!g(1) }; LEAVE { if &l.defined { LEAVE l(); if 0 { } elsif &k.defined { k() } } else { @r.push: "u$n" } }; my &c = -> { &k = -> { @r.push: "k$n" } }; c(); try self!f($n+1) if $n < 1; &d }; method z { self!f(0) } }; my class B does A {}; B.z; say @r｣,
    Q｢my @r; my role A { method g($n) { die "x" if $n; -> { @r.push: "L$n" } }; method f($n) { my &l = self.g($n); LEAVE { if &l.defined { l() } else { @r.push: "u$n" } }; try self.f($n+1) if $n < 1; 5 } }; my class B does A {}; B.f(0); say @r｣,
    Q｢my @r; my role A { method g($n) { die "x" if $n; $n+10 }; method f($n) { my $l = self.g($n); LEAVE { @r.push: $l.raku }; try self.f($n+1) if $n < 1; 5 } }; my class B does A {}; B.f(0); say @r｣,
    Q｢my @r; my class A { method g($n) { die "x" if $n; $n+10 }; method f($n) { my $l = self.g($n); my &d = -> { $l }; LEAVE { @r.push: $l.raku }; try self.f($n+1) if $n < 1; &d } }; A.f(0); say @r｣,
    Q｢my @r; my role A { method g($n) { die "x" if $n; $n+10 }; method f($n) { my $l = self.g($n); my &d = -> { $l }; LEAVE { @r.push: $l.raku }; try self.f($n+1) if $n < 1; &d } }; my class B does A {}; B.f(0); say @r｣,
    Q｢my @r; my class A { method g($n) { die "x" if $n; -> { @r.push: "L$n" } }; method f($n) { my &l = self.g($n); my &k; LEAVE { if &l.defined { LEAVE l(); if 0 { } elsif &k.defined { k() } } else { @r.push: "u$n" } }; my &c = -> { &k = -> { @r.push: "k$n" } }; c(); try self.f($n+1) if $n < 1; 5 } }; A.f(0); say @r｣,
    Q｢my @r; my role A { method g($n) { die "x" if $n; -> { @r.push: "L$n" } }; method f($n) { my &l = self.g($n); LEAVE { if &l.defined { LEAVE l(); 1 } else { @r.push: "u$n" } }; try self.f($n+1) if $n < 1; 5 } }; my class B does A {}; B.f(0); say @r｣,
    Q｢my @r; my role A { method g($n) { die "x" if $n; -> { @r.push: "L$n" } }; method f($n) { my &l = self.g($n); my &k; LEAVE { if &l.defined { 1 } else { @r.push: "u$n" } };  my &c = -> { &k = -> { @r.push: "k$n" } }; c(); try self.f($n+1) if $n < 1; 5 } }; my class B does A {}; B.f(0); say @r｣,
    Q｢my @r; my role A { method g($n) { die "x" if $n; -> { @r.push: "L$n" } }; method f($n) { my &l = self.g($n); LEAVE { @r.push: &l.defined };  try self.f($n+1) if $n < 1; my &d = -> { self!q(1) };  &d }; method !q($n) { } }; my class B does A {}; B.f(0); say @r｣,
    Q｢my role A { method g { die "x" }; method f { my $l = self.g; LEAVE { say $l.raku }; 5 } }; my class B does A {}; try B.f｣,
    Q｢my role A { method f { my $l = die "x"; LEAVE { say $l.raku }; 5 } }; my class B does A {}; try B.f｣,
    Q｢my role A { method f { my $l = die "x"; LEAVE { say $l.raku }; 5 } }; try A.f｣,
    Q｢my role A { method f { my $l = die "x"; say 1; CATCH { default { say $l.raku } } } }; my class B does A {}; try B.f｣,
    Q｢my class A { method f { my $l = die "x"; LEAVE { say $l.raku }; 5 } }; my class B is A {}; try B.f｣,
    Q｢my role A { method f { my @l = die "x"; LEAVE { say @l.raku }; 5 } }; my class B does A {}; try B.f｣,
    Q｢my role A { method f { my Int $l = die "x"; LEAVE { say $l.raku }; 5 } }; my class B does A {}; try B.f｣,
    Q｢my role A { method f($n) { my $l = $n ?? die("x") !! 3; LEAVE { say $l.raku }; try self.f(1) if !$n; 5 } }; my class B does A {}; try B.f(0)｣,
    Q｢my &g = do { sub g { 5 } }; say g(); sub f { my &h = do { sub h { 6 } }; h() }; say f(); say f()｣,
    Q｢sub f($n) { my &h = do { sub h { $n } }; f($n - 1) if $n; h() }; say f(2)｣,
);
my @expected = (
    "[u1 L0]\n",
    "[Any 10]\n",
    "[[] [10]]\n",
    "[u1 L0]\n",
    "[u1 k0 L0]\n",
    "[u1 k0 L0]\n",
    "[u1 L0]\n",
    "[Any 10]\n",
    "[Any 10]\n",
    "[Any 10]\n",
    "[u1 k0 L0]\n",
    "[u1 L0]\n",
    "[u1]\n",
    "[False True]\n",
    "Any\n",
    "Any\n",
    "Any\n",
    "Any\n",
    "Any\n",
    "[]\n",
    "Int\n",
    "Any\n3\n",
    "5\n6\n6\n",
    "2\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
