use MONKEY;
use Test;
# `self.Mu::clone(...)` copies the receiver with its class (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my class A { has $.q = 1 }; my class B is A { has $.r = 1; method clone(|c) { self.Mu::clone(|c) } }; say B.new.clone(r => 3).raku｣,
    Q｢my class A { has $.q = 1 }; my class B is A { has $.r = 1; method clone(|c) { self.Any::clone(|c) } }; say B.new.clone(r => 3).raku｣,
    Q｢my class A { has $.q = 1; method clone { callsame } }; my class B is A { has $.r = 1; method clone(|c) { self.Mu::clone(|c) } }; say B.new.clone(r => 3).raku｣,
    Q｢my class B { has $.r = 1; method clone(|c) { self.Mu::clone } }; my class C is B { }; say C.new(r => 9).clone.raku｣,
    Q｢my class B { has Int $.r = 1; }; my class C is B { has @.z }; say C.new(r => 9, z => [1]).Mu::clone(z => [2, 3]).raku; my $o = C.new(z => [1]); my $c = $o.Mu::clone; $c.z.push: 2; say $o.raku; try { $o.Mu::clone(r => "x") }; say $!.^name｣,
    Q｢my class H is Hash { has $.r = 1; method clone(|c) { self.Mu::clone(|c) } }; my $h = H.new; $h<a> = 1; say $h.clone.^name; say $h.clone.r｣,
    Q｢my class B { has $.r = 1; method clone(|c) { self.Mu::clone(|c) } }; say B.new.clone(r => 3).r｣,
    Q｢my class B { has $.r = 1; has @.a; }; my $b = B.new(a => [1]); my $c = $b.Mu::clone(r => 3, a => [4]); say $c.r, $c.a, $b.r, $b.a; say $b.Mu::clone.raku｣,
    Q｢my class B { has $.r = 1; }; say B.new.Any::clone(r => 3).raku｣,
    Q｢my class E { submethod CLONE { say "hook" }; has $.r = 1 }; say E.new.Mu::clone(r => 2).raku｣,
);
my @expected = (
    "B.new(r => 3, q => 1)\n",
    "B.new(r => 3, q => 1)\n",
    "B.new(r => 3, q => 1)\n",
    "C.new(r => 9)\n",
    "C.new(z => [2, 3], r => 9)\nC.new(z => [1, 2], r => 1)\nX::TypeCheck::Assignment\n",
    "H\n(Any)\n",
    "3\n",
    "3[4]1[1]\nB.new(r => 1, a => [1])\n",
    "B.new(r => 3)\n",
    "E.new(r => 2)\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
