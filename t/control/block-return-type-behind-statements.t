use Test;
use MONKEY-SEE-NO-EVAL;

# The return type of the pointy block of `for`, `if`, `with`, `given` and `while`.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 45;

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

shows Q:to/CODE/, "7\n";
    say (do without Int -> $x --> 7 { 1 })
    CODE

shows Q:to/CODE/, "\"5\"\n";
    say (do with 5 -> $x --> Str() { $x }).raku
    CODE

shows Q:to/CODE/, "\"5\"\n";
    say (do if 0 { 1 } orwith 5 -> $x --> Str() { $x }).raku
    CODE

shows Q:to/CODE/, "7\n";
    say (do unless 0 -> $x --> 7 { 1 })
    CODE

shows Q:to/CODE/, "(7, 7)\n";
    say (do for 1..3 -> $x, $y? --> 7 { 1 }).raku
    CODE

shows Q:to/CODE/, "(\"1\", \"5\", \"3\")\n";
    say (do for 1..3 -> $x --> Str() { if $x == 2 { 5 } else { $x } }).raku
    CODE

shows Q:to/CODE/, "(\"1\", \"3\")\n";
    say (do for 1..3 -> $x --> Str() { next if $x == 2; $x }).raku
    CODE

shows Q:to/CODE/, "ERR Type check failed for return value; expected Int:D but got Int (Int)";
    say (do for 1..3 -> $x --> Int:D { Int }).raku
    CODE

shows Q:to/CODE/, "(Nil, Nil, Nil)\n";
    say (do for 1..3 -> $x --> Nil { $x }).raku
    CODE

shows Q:to/CODE/, "Nil\n";
    say (do if 5 -> $x --> Nil { $x }).raku
    CODE

shows Q:to/CODE/, "7\n";
    sub f { with 5 -> $x --> 7 { $x } }; say f()
    CODE

shows Q:to/CODE/, "7\n";
    my &f = { if 5 -> $x --> 7 { $x } }; say f()
    CODE

shows Q:to/CODE/, "(7, 7)\n";
    say (eager for 1..2 -> $x --> 7 { $x }).raku
    CODE

shows Q:to/CODE/, "(7, 7).lazy\n";
    say (lazy for 1..2 -> $x --> 7 { $x }).List.raku
    CODE

shows Q:to/CODE/, "[7 7 7][2 3 4]\n";
    my @a = 1..3; my @r = do for @a <-> $x --> 7 { $x++ }; say @r, @a
    CODE

shows Q:to/CODE/, "(7, 7, 7).Seq\n";
    my $x = 3; say (do while $x -> $y --> 7 { $x-- }).raku
    CODE

shows Q:to/CODE/, "(7, 7, 7).Seq\n";
    my $x = 0; say (do until $x > 2 -> $y --> 7 { $x++ }).raku
    CODE

shows Q:to/CODE/, "(7, 7).Seq\n";
    my $x = 0; say (do repeat while $x < 2 -> $y --> 7 { $x++ }).raku
    CODE

shows Q:to/CODE/, "7\n";
    say (do if 5 -> --> 7 { 1 }).raku
    CODE

shows Q:to/CODE/, "(7, 7)\n";
    say (do for (1,2),(3,4) -> ($a, $b) --> 7 { $a }).raku
    CODE

shows Q:to/CODE/, "e\nERR Type check failed for return value; expected Str but got Bool (Bool::True)";
    say (do for 1..2 -> $x --> Str { 1; say "e" }).raku
    CODE

shows Q:to/CODE/, "ERR Type check failed for return value; expected E but got Int (5)";
    my subset E of Int where * %% 2; say (do for 2,4,5 -> $x --> E { $x }).raku
    CODE

shows Q:to/CODE/, "ERR Type check failed for return value; expected Array[Int] but got Int (1)";
    say (do for 1..2 -> $x --> Array[Int] { $x }).raku
    CODE

shows Q:to/CODE/, "ERR Type 'Nope' is not declared";
    say (do for 1..2 -> $x --> Nope { $x }).raku
    CODE

shows Q:to/CODE/, "(\"a\", \"a\")\n";
    say (do for 1..2 -> $x --> "a" { $x }).raku
    CODE

shows Q:to/CODE/, "ERR Type check failed for return value; expected Str but got Int (1)";
    sub f(::T $v) { do for 1..2 -> $x --> T { $x } }; say f("a")
    CODE

shows Q:to/CODE/, "(\"1 2\", \"1 2\")\n";
    say (do for 1..2 -> $x --> Str() { (1,2) }).raku
    CODE

shows Q:to/CODE/, "ERR Type check failed for return value; expected Int but got Slip (slip(1, 2))";
    say (do for 1..2 -> $x --> Int { |(1,2) }).raku
    CODE

shows Q:to/CODE/, "ERR Type check failed for return value; expected Str but got Int (5)";
    if 5 -> $x --> Str { $x } else { 1 }
    CODE

shows Q:to/CODE/, "8\na\nNil\n";
    sub f($v) { with $v -> $x --> Str { $x } else -> $y --> 8 { 1 } }; say f(Int); say f("a"); say try f(4)
    CODE

shows Q:to/CODE/, "\"4\"\n";
    sub f($v) { with $v -> $x, $y? --> Str() { $x } }; say f(4).raku
    CODE

shows Q:to/CODE/, "7\n";
    say (do if 5 -> $x, $y? --> 7 { $x })
    CODE

shows Q:to/CODE/, "(7, 7).Seq\n";
    my $i = 0; say (do while $i < 2 -> $x, $y? --> 7 { $i++ }).raku
    CODE

shows Q:to/CODE/, "(7, 7).Seq\n";
    my $i = 0; sub g { $i < 2 }; say (while g() -> $x --> 7 { $i++; when 5 { 3 } }).raku
    CODE

shows Q:to/CODE/, "ERR Type check failed for return value; expected Str but got Int (3)";
    sub f(&c) { c(3) }; say f(-> $y { if $y -> $x --> Str { $x } else { 2 } })
    CODE

shows Q:to/CODE/, "(7,)\n";
    say (do for (sub (Int $x --> Str) { "a" },) -> &f:(Int --> Str) --> 7 { f(1) }).raku
    CODE

shows Q:to/CODE/, "(7 7)\n";
    my class A { method m { do for 1..2 -> $x --> 7 { $x } } }; say A.m
    CODE

shows Q:to/CODE/, "7\n";
    my class A { method m($v) { if $v -> $x --> 7 { $x } } }; for 1..200 { A.m(3) }; say A.m(3)
    CODE

shows Q:to/CODE/, "3500\n";
    sub f($v) { if $v -> $x --> 7 { $x } }; my $s = 0; for 1..500 { $s += f(3) }; say $s
    CODE

shows Q:to/CODE/, "3500\n";
    sub f($v) { my $r = do if $v -> $x --> 7 { $x }; $r }; my $s = 0; for 1..500 { $s += f(3) }; say $s
    CODE

shows Q:to/CODE/, "(7, 7, 7).Seq\n";
    say ((1..3).map: { do if $_ -> $x --> 7 { $x } }).raku
    CODE

shows Q:to/CODE/, "ERR Undeclared routine:";
    say (do for 1 -> $x --> Array[Nope] { [] }).elems
    CODE

shows Q:to/CODE/, "ERR Type 'Nope' is not declared";
    sub f { while 0 -> $x --> Nope { 1 } }; say 1
    CODE

shows Q:to/CODE/, "ERR Type 'Nope' is not declared";
    with 5 -> $x --> Nope { say $x }
    CODE

shows Q:to/CODE/, "ERR Type 'Nope' is not declared";
    given 5 -> $x --> Nope { say $x }
    CODE
