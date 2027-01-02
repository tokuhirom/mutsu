use MONKEY;
use Test;
# The exception of a LEAVE replaces a `return`, `next` or `last` that is leaving the block (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢sub caught(&o) { my Exception $e; { CATCH { default { $e = $_ } }; o() }; $e }; sub w(&b) { my &ret = -> { return 5 }; b(&ret); 6 }; say caught({ w(-> &r { LEAVE die "x"; r(); 7 }) }).raku｣,
    Q｢sub caught(&o) { my Exception $e; { CATCH { default { $e = $_ } }; o() }; $e }; say caught({ for 1, 2 { LEAVE die "x"; next } }).raku｣,
    Q｢sub caught(&o) { my Exception $e; { CATCH { default { $e = $_ } }; o() }; $e }; say caught({ for 1, 2 { { LEAVE die "x"; last } } }).raku｣,
    Q｢sub caught(&o) { my Exception $e; { CATCH { default { $e = $_ } }; o() }; $e }; sub f { LEAVE die "x"; return 4 }; say caught({ f }).raku｣,
    Q｢sub caught(&o) { my Exception $e; { CATCH { default { $e = $_ } }; o() }; $e }; sub f { { LEAVE die "x"; return 4 }; 8 }; say caught({ f }).raku｣,
    Q｢sub caught(&o) { my Exception $e; { CATCH { default { $e = $_ } }; o() }; $e }; sub f { if 1 { LEAVE die "x"; return 4 }; 8 }; say caught({ f }).raku｣,
    Q｢sub caught(&o) { my Exception $e; { CATCH { default { $e = $_ } }; o() }; $e }; sub h(&r) { LEAVE die "x"; r(); 7 }; sub f { h({ return 4 }); 8 }; say caught({ f }).raku｣,
    Q｢sub caught(&o) { my Exception $e; { CATCH { default { $e = $_ } }; o() }; $e }; sub f { (1,).map({ LEAVE die "x"; return 4 }).eager; 8 }; say caught({ f }).raku｣,
    Q｢sub caught(&o) { my Exception $e; { CATCH { default { $e = $_ } }; o() }; $e }; my class A { has &.h; method f { &!h({ return 4 }); 8 } }; say caught({ A.new(h => -> &r { unless 0 { LEAVE die "x"; r(); 3 } }).f }).raku｣,
    Q｢sub f { LEAVE die "x"; return 4 }; say (try f); say $!.raku｣,
    Q｢sub f { LEAVE die "x"; 4 }; say (try f); say $!.raku｣,
    Q｢sub f { LEAVE die "x"; die "y" }; say (try f); say $!.raku｣,
    Q｢sub f { KEEP die "x"; return 4 }; say (try f); say $!.raku｣,
    Q｢sub f { LEAVE { return 5 }; return 4 }; say f｣,
    Q｢sub f { LEAVE die "x"; die "y" }; try f; say $!.raku｣,
    Q｢sub f { LEAVE die "x"; LEAVE die "w"; return 4 }; try f; say $!.raku｣,
    Q｢sub f { LEAVE { next }; return 4 }; for 1, 2 { f; say "no" }; say 1｣,
    Q｢for 1, 2 { { LEAVE { last }; next }; }; say 5｣,
    Q｢for 1, 2 { { LEAVE { last }; die "q" }; }; say 5｣,
    Q｢sub f { { LEAVE { return 5 }; die "q" }; }; say f｣,
    Q｢sub f { LEAVE die "x"; fail "y" }; my $r = (try f); say $!.raku｣,
    Q｢sub f { try { LEAVE die "x"; return 4 }; 8 }; say f｣,
    Q｢sub f { { LEAVE die "x"; return 4 }; CATCH { default { say "in ", .message; 9 } }; 8 }; say f｣,
    Q｢sub f { { LEAVE die "x"; die "y" }; CATCH { default { say "in ", .message; 9 } }; 8 }; say f｣,
);
my @expected = (
    "X::AdHoc.new(payload => \"x\")\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "Nil\nX::AdHoc.new(payload => \"x\")\n",
    "Nil\nX::AdHoc.new(payload => \"x\")\n",
    "Nil\nX::AdHoc.new(payload => \"x\")\n",
    "Nil\nX::AdHoc.new(payload => \"x\")\n",
    "5\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "X::PhaserExceptions.new(exceptions => [X::AdHoc.new(payload => \"w\"), X::AdHoc.new(payload => \"x\")])\n",
    "1\n",
    "5\n",
    "5\n",
    "5\n",
    "X::AdHoc.new(payload => \"x\")\n",
    "8\n",
    "in x\nNil\n",
    "in y\nin x\nNil\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
