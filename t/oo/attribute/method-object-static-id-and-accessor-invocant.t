use MONKEY;
use Test;
# `static_id` of a role's method, and the invocant type of an accessor (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my class A { method d { 5 }; method e { 5 } }; my class B is A { }; say A.^find_method('d').static_id == B.^find_method('d').static_id; say A.^find_method('d').static_id == A.^find_method('e').static_id｣,
    Q｢my role P[$x] { method d { $x } }; my class A does P[1] { }; my class B does P[2] { }; say A.^find_method('d').static_id == B.^find_method('d').static_id｣,
    Q｢sub f { -> { 5 } }; say f().static_id == f().static_id; sub g { }; say &g.static_id == &g.static_id; say &g.static_id == &f.static_id; say &g.static_id.^name｣,
    Q｢my role P { method d { 5 } }; my $x = 5 but P; my $y = 6 but P; say $x.^find_method('d').static_id == $y.^find_method('d').static_id｣,
    Q｢my role P { has $.a; method d { 5 } }; my role Q does P { }; my class A does Q { }; my class B does P { }; say A.^find_method('d').static_id == B.^find_method('d').static_id; say A.^find_method('a').static_id == B.^find_method('a').static_id｣,
    Q｢my role R { has $.x; method m { } }; my class A does R { }; for <x m> -> $n { my $m = A.^find_method($n) // next; say $n, " ", $m.signature.raku, " ", $m.signature.params[0].type.^name }｣,
    Q｢my class A { has $.x }; my class B is A { }; my $m = B.^find_method('x'); say $m.signature.raku｣,
);
my @expected = (
    "True\nFalse\n",
    "True\n",
    "True\nTrue\nFalse\nInt\n",
    "True\n",
    "True\nFalse\n",
    "x :(A:D \$:: *\%_) A:D\nm :(A \$:: *\%_) A\n",
    ":(A:D \$:: *\%_)\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
