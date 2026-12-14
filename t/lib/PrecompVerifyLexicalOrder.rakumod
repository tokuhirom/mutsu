unit module PrecompVerifyLexicalOrder;

# A routine whose sibling routines become frame lexicals, at routine scope
# (ADR-0113's pass) and at unit scope (the block pass), and a grammar token
# whose body is an empty literal. Each once compiled differently from one
# process to the next, which a warm MUTSU_PRECOMP_VERIFY run rejects.

our sub render(\obj) is export {
    my str @out;
    sub alpha(\x --> Nil) { @out.push("a" ~ x) }
    sub bravo(\x --> Nil) { @out.push("b" ~ x) }
    sub charlie(\x --> Nil) { @out.push("c" ~ x) }
    sub delta(\x --> Nil) { @out.push("d" ~ x) }
    sub echo(\x --> Nil) { @out.push("e" ~ x) }
    sub foxtrot(\x --> Nil) { @out.push("f" ~ x) }
    sub walk(\x --> Nil) {
        alpha(x); bravo(x); charlie(x); delta(x); echo(x); foxtrot(x);
    }
    walk(obj);
    @out.join(',')
}

my sub fail-one(str $t, int $p) { die "one $t at $p" }
my sub fail-two(str $t, int $p) { die "two $t at $p" }
my sub fail-three(str $t, int $p) { die "three $t at $p" }
my sub fail-four(str $t, int $p) { die "four $t at $p" }
my sub fail-five(str $t, int $p) { die "five $t at $p" }

my sub check(str $text, int $pos) {
    fail-one($text, $pos) if $pos == 1;
    fail-two($text, $pos) if $pos == 2;
    fail-three($text, $pos) if $pos == 3;
    fail-four($text, $pos) if $pos == 4;
    fail-five($text, $pos) if $pos == 5;
    "fine $text"
}

our sub checked(Str $text, Int $pos) is export {
    my $r = try check($text, $pos);
    $r // $!.message
}

grammar EmptyToken is export {
    token TOP { <nothing> 'x' <nothing> }
    token nothing { '' }
}
