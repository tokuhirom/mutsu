use MONKEY;
use Test;
# A `next`, `last` or `leave` in a LEAVE beside the other ways out (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢sub t { LEAVE { try { leave } }; return 1 }; say t()｣,
    Q｢sub t { { LEAVE { try { leave } }; return 1 }; 3 }; say t()｣,
    Q｢sub t { for 1..2 { { LEAVE { die "q" }; LEAVE { last }; next }; say "n" }; 2 }; say t()｣,
    Q｢sub t { for 1..2 { { LEAVE { last }; LEAVE { die "q" }; next }; say "n" }; 2 }; say t()｣,
    Q｢sub t { for 1..2 { { LEAVE { return 7 }; { LEAVE { next }; return 1 } }; say "n" }; 5 }; say t()｣,
    Q｢sub t { for 1..2 { LEAVE { die "q" }; LEAVE { last }; 3 }; 2 }; say t()｣,
    Q｢sub t { { LEAVE { return 7 }; { LEAVE { next }; return 1 } }; 5 }; for 1..2 { say t(); say "k" }｣,
    Q｢sub t { { LEAVE { return 7 }; next }; 5 }; for 1..2 { say t(); say "k" }｣,
    Q｢sub t { for 1..3 { { LEAVE { die "q" }; LEAVE { next }; return 4 }; say "n" }; 2 }; say t()｣,
    Q｢sub t { for 1..3 { { LEAVE { next }; LEAVE { return 8 }; 4 }; say "n" }; 2 }; say t()｣,
    Q｢sub t { for 1..3 { { LEAVE { return 8 }; LEAVE { next }; 4 }; say "n" }; 2 }; say t()｣,
    Q｢sub t { for 1..3 { { LEAVE { last }; LEAVE { next }; LEAVE { die "x" }; 4 }; say "n" }; 2 }; say t()｣,
);
my @expected = (
    "1\n",
    "1\n",
    "2\n",
    "2\n",
    "5\n",
    "2\n",
    "",
    "",
    "2\n",
    "8\n",
    "2\n",
    "2\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
