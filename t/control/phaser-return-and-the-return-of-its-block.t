use MONKEY;
use Test;
# A `return` or `fail` in a LEAVE against the exit that is leaving the block (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢sub t { { LEAVE { fail "ff" }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { LEAVE { fail "ff" }; fail "b" }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { LEAVE { fail "ff" }; return 1 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { LEAVE { die "ff" }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { LEAVE { die "p" }; LEAVE { return 9 }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.^name !! $r.raku｣,
    Q｢sub t { { UNDO { fail "ff" }; return Nil }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { KEEP { fail "ff" }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { LEAVE { die "p" }; LEAVE { return 9 }; return 1 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.^name !! $r.raku｣,
    Q｢sub t { for 1, 2 { { LEAVE { fail "ff" }; next }; }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { LEAVE { fail "ff" }; 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { if 1 { LEAVE { fail "ff" }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { LEAVE { { fail "ff" } }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub h { fail "hh" }; sub t { { LEAVE { h() }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub h { fail "hh" }; sub t { { LEAVE { h().foo }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { LEAVE { return 9 }; LEAVE { die "p" }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.^name !! $r.raku｣,
    Q｢sub t { { LEAVE { die "p" }; LEAVE { return 9 }; 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.^name !! $r.raku｣,
    Q｢sub t { { LEAVE { return 9 }; return 1 }; 2 }; say t｣,
    Q｢sub t { LEAVE { return 9 }; return 1 }; say t｣,
    Q｢sub t { { LEAVE { return 9 }; 1 }; 2 }; say t｣,
    Q｢sub t { { LEAVE { return 9 }; fail "b" }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { LEAVE { return 9 }; fail "b" }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { LEAVE { fail "ff" }; fail "b" }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { LEAVE { return 9 }; return 1 } }; say t｣,
    Q｢sub t { if 1 { LEAVE { return 9 }; return 1 } }; say t｣,
    Q｢sub t { { LEAVE { fail "ff" }; return 1 } }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢my class A { method t { { LEAVE { return 9 }; return 1 }; 2 } }; say A.t｣,
    Q｢my class A { method t { LEAVE { fail "ff" }; return 1 } }; my $r = try { A.t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { LEAVE { fail "ff" }; die "b" }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { LEAVE { fail "ff" }; die "b" }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { { LEAVE { return 9 }; die "b" }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { LEAVE { die "p" }; LEAVE { die "q" }; return 1 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.^name !! $r.raku｣,
    Q｢sub t { { LEAVE { die "p" }; LEAVE { die "q" }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.^name !! $r.raku｣,
    Q｢sub t { { LEAVE { die "p" }; LEAVE { fail "q" }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.^name !! $r.raku｣,
    Q｢sub t { for 1, 2 { LEAVE { die "p" }; LEAVE { next }; return 1 }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.^name !! $r.raku｣,
    Q｢sub t { { LEAVE { die "p" }; LEAVE { return 9 }; fail "b" }; 2 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { LEAVE { return 9 }; LEAVE { return 8 }; return 1 }; say t｣,
    Q｢sub t { LEAVE { return 9 }; LEAVE { return 8 }; 1 }; say t｣,
    Q｢sub t { LEAVE { die "p" }; LEAVE { return 8 }; 1 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
    Q｢sub t { LEAVE { return 8 }; LEAVE { die "p" };  1 }; my $r = try { t() }; say $!.defined ?? "E" ~ $!.message !! $r.raku｣,
);
my @expected = (
    "1\n",
    "Eb\n",
    "Eff\n",
    "Eff\n",
    "1\n",
    "Any\n",
    "1\n",
    "9\n",
    "2\n",
    "Eff\n",
    "1\n",
    "1\n",
    "Ehh\n",
    "Ehh\n",
    "1\n",
    "9\n",
    "1\n",
    "9\n",
    "9\n",
    "Eb\n",
    "9\n",
    "Eff\n",
    "1\n",
    "1\n",
    "1\n",
    "1\n",
    "Eff\n",
    "Eff\n",
    "Eff\n",
    "9\n",
    "EX::PhaserExceptions\n",
    "EX::PhaserExceptions\n",
    "1\n",
    "2\n",
    "Eb\n",
    "8\n",
    "8\n",
    "8\n",
    "8\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
