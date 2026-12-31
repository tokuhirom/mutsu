use Test;
use MONKEY-SEE-NO-EVAL;

# a := of an inner variable leaves nothing for an enclosing one of its name
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 19;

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

shows Q«my $y = 20; sub run($n) { my $x = 1; once { my $x; $x := $y }; $x = 60; $x }; run(1); run(0); say $y»,
    "20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; if $n { my $x; $x := $y }; $x++; $x }; run(1); run(0); say $y»,
    "20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; if $n { my $x; $x := $y }; $x = 60; $x }; run(1); say run(0); say $y»,
    "60\n20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; if $n { my $x; $x := $y }; $x = 60; $x }; say run(1); say $y»,
    "60\n20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; for ^$n { my $x; $x := $y }; $x++; $x }; run(1); run(0); say $y»,
    "20\n";
shows Q«my $y = 20; sub run($n) { my $k = 0; my $x = 1; while $k++ < $n { my $x; $x := $y }; $x++; $x }; run(1); run(0); say $y»,
    "20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; loop (my $i = 0; $i < $n; $i++) { my $x; $x := $y }; $x = 5; $x }; run(2); run(0); say $y»,
    "20\n";
shows Q«my $y = 20; sub run() { for ^2 { state $x = 2; $x := $y; LEAVE { 1 } }; my $x = 1; $x = 7 }; run; run; say $y»,
    "20\n";
shows Q«class A { has $!v = 20; method v { $!v }; method run($n) { my $x = 1; if $n { my $x; $x := $!v }; $x++; $x } }; my $a = A.new; $a.run(1); $a.run(0); say $a.v»,
    "20\n";
shows Q«sub run($n, $y is rw) { my $x = 1; if $n { my $x; $x := $y }; $x++; $x }; my $q = 20; run(1, $q); run(0, $q); say $q»,
    "20\n";
shows Q«my $y = 20; for 1, 0 -> $n { my $x = 1; if $n { my $x; $x := $y }; $x++ }; say $y»,
    "20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; if $n { my $x := $y; $x }; $x++; $x }; run(1); run(0); say $y»,
    "20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; if $n { my $x; $x := $y; $x = 21 }; $x++; $x }; run(1); say run(0); say $y»,
    "2\n21\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; if $n { my $x; $x := $y } else { my $x = 3; $x++ }; $x++; $x }; run(1); say run(0); say $y»,
    "2\n20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; if $n { if $n { my $x; $x := $y } }; $x++; $x }; run(1); say run(0); say $y»,
    "2\n20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; given $n { when 1 { my $x; $x := $y } }; $x++; $x }; run(1); say run(0); say $y»,
    "2\n20\n";
shows Q«my $y = 20; sub run($n) { my $x = 1; try { my $x; die if !$n; $x := $y }; $x++; $x }; run(1); say run(0); say $y»,
    "2\n20\n";
shows Q«my $y = 20; sub run($n) { my int $x = 1; if $n { my $x; $x := $y }; $x++; $x }; run(1); say run(0); say $y»,
    "2\n20\n";
shows Q«my $y = 20; sub run($n, $x is copy) { if $n { my $x; $x := $y }; $x++; $x }; run(1, 3); say run(0, 4); say $y»,
    "5\n20\n";
