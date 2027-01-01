use Test;
use MONKEY-SEE-NO-EVAL;

# A variable that a routine declares beside an outer one of the same name, read and written by code that runs in a unit or block of its own: `EVAL`, a code block of a regex, `try`, `gather`, a parameter default, a `.map` block (#26121).
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 89;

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

shows Q«module M1 { { my $n = 1; our sub f { my $r = do { my $n = 5; gather { take $n++; take $n }.join("-") }; "$r $n" } } }; say M1::f(), "|", M1::f()»,
    "5-6 1|5-6 1\n";
shows Q«module N2 { { my $n = 1; our sub f { my $r = do { my $n = 5; EVAL q[$n++; $n] }; "$r $n" } } }; say N2::f(), "|", N2::f()»,
    "6 1|6 1\n";
shows Q«class C3 { my $n = 1; method f { my $r = do { my $n = 5; my sub h { try { $n } }; h() }; $n++; "$r $n" } }; say C3.f, "|", C3.f»,
    "5 2|5 3\n";
shows Q«my $n = 1; sub f { my $r = do { my $n = 5; EVAL q[$n++; $n] }; "$r $n" }; say f(), "|", f()»,
    "6 1|6 1\n";
shows Q«class C5 { my $n = 1; method f { for 1, 2 { my $n = $_ * 10; my sub h { $n += 1; try { $n += 1 } }; h(); print $n, " " }; $n } }; say C5.f, "|", C5.f»,
    "12 22 12 22 1|1\n";
shows Q«class C6 { my $n = 1; method f { my $r = do { my $n = 5; "5" ~~ /5 { $n++ }/; $n }; "$r $n" } }; say C6.f, "|", C6.f»,
    "6 1|6 1\n";
shows Q«class C7 { my $n = 1; method f { my $r = do { my $n = 5; my sub h { EVAL q[$n++] }; h() ~ $n }; "$r $n" } }; say C7.f, "|", C7.f»,
    "56 1|56 1\n";
shows Q«class C8 { my $n = 1; method f { my $r = do { my $n = 5; my sub h { with 3 { $n += $_ }; $n }; h() }; "$r $n" } }; say C8.f, "|", C8.f»,
    "8 1|8 1\n";
shows Q«class C9 { my $n = 1; method f { my $r = do { my $n = 5; my sub h($x = $n) { $x + $n }; h() }; "$r $n" } }; say C9.f, "|", C9.f»,
    "10 1|10 1\n";
shows Q«class C10 { my $n = 1; method f { my $r = do { my $n = 5; my sub h { try { $n } }; h() }; "$r $n" } }; say C10.f, "|", C10.f»,
    "5 1|5 1\n";
shows Q«class C11 { my $n = 1; method f { my $r = do { my $n = 5; my sub h { try $n }; h() }; "$r $n" } }; say C11.f, "|", C11.f»,
    "5 1|5 1\n";
shows Q«class C12 { my $n = 1; method f { my $r = do { my $n = 5; my sub h { my $q = try { $n }; $q }; h() }; "$r $n" } }; say C12.f, "|", C12.f»,
    "5 1|5 1\n";
shows Q«class C13 { my $n = 1; method f { my $n = 5; my sub h { try { $n } }; h() } }; say C13.f, "|", C13.f»,
    "5|5\n";
shows Q«class C14 { my $n = 1; method f { my $n = 5; my sub h { $n ~= 3; $n }; h() ~ $n }; method g { $n } }; say C14.f, "|", C14.f, C14.g»,
    "5353|53531\n";
shows Q«class C15 { my $n = 1; method f { my $n = 5; my sub h { $n //= 3; $n max= 9; $n }; h() ~ $n }; method g { $n } }; say C15.f, "|", C15.f, C15.g»,
    "99|991\n";
shows Q«class C16 { my $n = 1; method f { my $n = 5; my sub h { my $q = ($n += 3); $q }; h() ~ $n }; method g { $n } }; say C16.f, "|", C16.f, C16.g»,
    "88|881\n";
shows Q«class C17 { my $n = 1; method f { my $n = 5; my sub h($x = $n) { $x }; h() ~ $n } }; say C17.f, "|", C17.f»,
    "55|55\n";
shows Q«class C18 { my $n = 1; method f { my $n = 5; my sub h(:$x = $n) { $x }; h() ~ $n } }; say C18.f, "|", C18.f»,
    "55|55\n";
shows Q«class C19 { my $n = 1; method f { my $n = 5; my sub h($x = $n + 1) { $x }; h() ~ $n } }; say C19.f, "|", C19.f»,
    "65|65\n";
shows Q«class C20 { my $n = 1; method f { my $n = 5; my sub h($x where { $x == $n }) { $x }; h(5) ~ $n } }; say C20.f, "|", C20.f»,
    "55|55\n";
shows Q«module M21 { my $n = 1; our sub f { my $r = do { my $n = 5; my sub h { with 3 { $n += $_ }; $n }; h() ~ $n }; "$r $n" } }; say M21::f(), "|", M21::f()»,
    "88 1|88 1\n";
shows Q«class C22 { my $n = 1; method f { my $r = do { my $n = 5; "5x" ~~ /5 { $n++ } x/; $n }; "$r $n" } }; say C22.f, "|", C22.f»,
    "6 1|6 1\n";
shows Q«class C23 { my $n = 1; method f { my $r = do { my $n = 5; "5x" ~~ /5 <?{ $n == 5 }> x/; "$/ $n" }; "$r $n" } }; say C23.f, "|", C23.f»,
    "5x 5 1|5x 5 1\n";
shows Q«class C24 { my $n = 1; method f { my $r = do { my $n = 5; "5x" ~~ /5 { $n = 7 } x/; "$/ $n" }; "$r $n" } }; say C24.f, "|", C24.f»,
    "5x 7 1|5x 7 1\n";
shows Q«class C25 { my $n = 1; method f { my $r = do { my $n = 5; "15" ~~ /<{ $n }>/; "$/ $n" }; "$r $n" } }; say C25.f, "|", C25.f»,
    "5 5 1|5 5 1\n";
shows Q«class C26 { my $n = 1; method f { my $r = do { my $n = 5; my $s = "aa"; $s ~~ s:g/a { $n++ }/b/; "$s $n" }; "$r $n" } }; say C26.f, "|", C26.f»,
    "bb 7 1|bb 7 1\n";
shows Q«class C27 { my $n = 1; method f { my $n = 5; "5x" ~~ /5 { $n++ } x/; $n } }; say C27.f, "|", C27.f»,
    "6|6\n";
shows Q«my $n = 1; sub f { my $r = do { my $n = 5; "5x" ~~ /5 { $n++ } x/; $n }; "$r $n" }; say f(), "|", f()»,
    "6 1|6 1\n";
shows Q«module M29 { my $n = 1; our sub f { my $r = do { my $n = 5; "5x" ~~ /5 { $n++ } x/; $n }; "$r $n" } }; say M29::f(), "|", M29::f()»,
    "6 1|6 1\n";
shows Q«module M30 { our $n = 1; our sub f { my $r = do { my $n = 5; "5x" ~~ /5 { $n++ } x/; $n }; "$r $n" } }; say M30::f(), "|", M30::f()»,
    "6 1|6 1\n";
shows Q«my $n = 1; sub f { if 1 { my $n = 5; print EVAL(q[$n]) }; $n }; say f(), "|", f()»,
    "551|1\n";
shows Q«my $n = 1; sub f { for 5, 6 { my $n = $_; print EVAL(q[$n]) }; $n }; say f(), "|", f()»,
    "56561|1\n";
shows Q«my $n = 1; sub f { for 5, 6 -> $n { print EVAL(q[$n]) }; $n }; say f(), "|", f()»,
    "56561|1\n";
shows Q«my @n = 1; sub f { my $r = do { my @n = 5; EVAL q[@n.push(6); @n.elems] }; "$r @n[]" }; say f(), "|", f()»,
    "2 1|2 1\n";
shows Q«class C35 { my $n = 1; my token t { x { $n++ } }; method f { my $n = 5; "x6" ~~ /<t> { $n++ } 6/; $n }; method g { $n } }; say C35.f, C35.g, "|", C35.f, C35.g»,
    "62|63\n";
shows Q«class C36 { my $n = 1; my token t { x { $n++ } }; method f { my $n = 5; "x6" ~~ /<t> 6/; $n }; method g { $n } }; say C36.f, C36.g, "|", C36.f, C36.g»,
    "52|53\n";
shows Q«my $n = 1; sub f { for 1, 2 { my $n = 5 + $_; EVAL q[$n++]; print $n }; $n }; say f(), f(), $n»,
    "7878111\n";
shows Q«my $n = 1; sub g { $n++ }; sub f { my $r = do { my $n = 5; "x" ~~ /x { g(); $n++ }/; $n }; "$r $n" }; say f(), f(), $n»,
    "6 26 33\n";
shows Q«my $n = 1; sub f { my $r = do { my $n = 5; EVAL q["x" ~~ /x { $n++ }/; $n] }; "$r $n" }; say f(), f(), $n»,
    "6 16 11\n";
shows Q«my $n = 1; sub f { my $r = do { my $n = 5; EVAL q[EVAL '$n++'; $n] }; "$r $n" }; say f(), f(), $n»,
    "6 16 11\n";
shows Q«class C41 { my $n = 1; method f { my $n = 5; my sub h { try { $n++; $n++ } }; h(); $n }; method g { $n } }; say C41.f, C41.f, C41.g»,
    "771\n";
shows Q«class C42 { my $n = 1; method f { my $n = 5; my sub h { try { die "x"; CATCH { default { $n++ } } } }; h(); $n }; method g { $n } }; say C42.f, C42.f, C42.g»,
    "661\n";
shows Q«class C43 { my $n = 1; method f { my $n = 5; my sub h { try { try { $n++ } } }; h(); $n }; method g { $n } }; say C43.f, C43.f, C43.g»,
    "661\n";
shows Q«class C44 { my @n = 1; method f { my @n = 5; my sub h { try { @n.push: 3; @n[0]++ } }; h(); @n }; method g { @n } }; say C44.f, C44.f, C44.g»,
    "[6 3][6 3][1]\n";
shows Q«class C45 { my %n = a => 1; method f { my %n = a => 5; my sub h { try { %n<a>++ } }; h(); %n }; method g { %n } }; say C45.f, C45.f, C45.g»,
    "\{a => 6}\{a => 6}\{a => 1}\n";
shows Q«class C46 { my $n = 1; method f { my $n = 5; my sub h { { $n++; $n += 2 } }; h(); $n }; method g { $n } }; say C46.f, C46.f, C46.g»,
    "881\n";
shows Q«class C47 { my @n = 1; method f { my @n = 5; "x" ~~ /x { @n.push: 1; @n[0]++ }/; @n }; method g { @n } }; say C47.f, C47.f, C47.g»,
    "[6 1][6 1][1]\n";
shows Q«class C48 { my $n = 1; method f($n) { "$n" ~~ /$n { print $n }/; "a" ~~ /a <?{ $n == 4 }>/ }; method g { $n } }; say C48.f(4).Str, C48.g»,
    "4a1\n";
shows Q«class C49 { my $n = 1; method f { for 3, 4 -> $n { "a" ~~ /a { print $n }/ }; $n } }; say C49.f»,
    "341\n";
shows Q«class C50 { my $n = 1; method f { my $n = 5; my sub h { EVAL q[$n++] }; h() ~ $n } }; say C50.f, "|", C50.f»,
    "56|56\n";
shows Q«module N51 { { my $n = 1; our sub f { my $r = do { my $n = 5; EVAL q[$n = 9; $n] }; "$r $n" } } }; say N51::f(), "|", N51::f()»,
    "9 1|9 1\n";
shows Q«module N52 { { my $n = 1; our sub f { my $r = do { my $n = 5; EVAL q[$n += 3; $n] }; "$r $n" } } }; say N52::f(), "|", N52::f()»,
    "8 1|8 1\n";
shows Q«module N53 { { my $n = 1; our sub f { my $r = do { my $n = 5; (gather { take $n }).join }; "$r $n" } } }; say N53::f(), "|", N53::f()»,
    "5 1|5 1\n";
shows Q«module N54 { { my $n = 1; our sub f { do { my $n = 5; say (gather { take $n }).join }; $n } } }; say N54::f(), "|", N54::f()»,
    "5\n5\n1|1\n";
shows Q«module N55 { { my $n = 1; sub f is export { my $r = do { my $n = 5; (gather { take $n }).join }; "$r $n" }; say f() } }»,
    "5 1\n";
shows Q«module N56 { { my $n = 1; our sub f { my $r; if 1 { my $n = 5; $r = EVAL q[$n++; $n]; $r ~= $n }; "$r $n" } } }; say N56::f(), "|", N56::f()»,
    "66 1|66 1\n";
shows Q«module N57 { { my $n = 1; our sub f { my $r; for 1 { my $n = 5; $r = EVAL q[$n++; $n]; $r ~= $n }; "$r $n" } } }; say N57::f(), "|", N57::f()»,
    "66 1|66 1\n";
shows Q«sub f { my $n = 1; my sub g { my $r = do { my $n = 5; EVAL q[$n++; $n] }; "$r $n" }; g() }; say f(), "|", f()»,
    "6 1|6 1\n";
shows Q«sub f { my $n = 1; my sub g { my $r = do { my $n = 5; (gather { take $n++; take $n }).join }; "$r $n" }; g() }; say f(), "|", f()»,
    "56 1|56 1\n";
shows Q«sub f { my $n = 1; my sub g { my $r = do { my $n = 5; "xy" ~~ /x { $n++ } y/; $n }; "$r $n" }; g() }; say f(), "|", f()»,
    "6 1|6 1\n";
shows Q«sub f { my $n = 1; my sub g { my $r = do { my $n = 5; my $s = "xy"; $s ~~ s/x { $n++ } y//; $n }; "$r $n" }; g() }; say f(), "|", f()»,
    "6 1|6 1\n";
shows Q«class C62 { my $n = 1; our sub f { my $n = 5; my sub h { EVAL q[$n++] }; h() ~ $n } }; say C62::f(), "|", C62::f()»,
    "56|56\n";
shows Q«class C63 { my $n = 1; our sub f { my $n = 5; my sub h($x = $n) { $x }; h() ~ $n } }; say C63::f(), "|", C63::f()»,
    "55|55\n";
shows Q«class C64 { my $n = 1; method f { my $n = 5; my sub h($x = $n, *@a) { $x }; h() ~ $n } }; say C64.f, "|", C64.f»,
    "55|55\n";
shows Q«class C65 { my $n = 1; method f { my $n = 5; my sub h($x = { $n }()) { $x }; h() ~ $n } }; say C65.f, "|", C65.f»,
    "55|55\n";
shows Q«class C66 { my $n = 1; method f { my $n = 5; my sub h($x = $n) { $x ~ $n }; h() ~ $n } }; say C66.f, "|", C66.f»,
    "555|555\n";
shows Q«class C67 { my $n = 1; method f { my $n = 5; my sub h { EVAL q[$n = 7; $n] }; h() ~ $n } }; say C67.f, "|", C67.f»,
    "77|77\n";
shows Q«class C68 { my $n = 1; method f { my $n = 5; my sub h { EVAL q[$n = 7]; EVAL q[$n] }; h() ~ $n } }; say C68.f, "|", C68.f»,
    "77|77\n";
shows Q«class C69 { my $n = 1; method f { my $n = 5; my sub h { EVAL q[$n = 7]; }; h(); EVAL q[$n] }; method g { $n } }; say C69.f, "|", C69.f, C69.g»,
    "7|71\n";
shows Q«module C70 { my $n = 1; our sub f { my $n = 5; my sub h { EVAL q[$n = 7; $n] }; h() ~ $n } }; say C70::f, "|", C70::f»,
    "77|77\n";
shows Q«class C71 { { my $n = 1; method f { for 1, 2 { my $n = $_; my &h = { $n++ }; h() }; $n } } }; say C71.f; say C71.f»,
    "1\n1\n";
shows Q«class C72 { { my $n = 1; method f { for 1, 2 { my $n = $_ }; $n } } }; say C72.f; say C72.f»,
    "1\n1\n";
shows Q«class C73 { { my $n = 1; method f { for 1, 2 { my $n = $_; gather { take $n } }; $n } } }; say C73.f; say C73.f»,
    "1\n1\n";
shows Q«class C74 { { my $n = 1; method f { if 1 { my $n = 4; my &h = { $n++ }; h() }; $n } } }; say C74.f; say C74.f»,
    "1\n1\n";
shows Q«class C75 { { my $n = 1; method f { while 1 { my $n = 4; my &h = { $n++ }; h(); last }; $n } } }; say C75.f; say C75.f»,
    "1\n1\n";
shows Q«class C76 { { my $n = 1; method f { for 1 { my $n = 4; EVAL q[$n++] }; $n } } }; say C76.f; say C76.f»,
    "1\n1\n";
shows Q«module M77 { my $n = 1; our sub f { (1,2).map({ EVAL q[$n = $n + 1] }).join("-") } }; say M77::f(); say M77::f()»,
    "2-3\n4-5\n";
shows Q«module M78 { my $n = 1; our sub f { (1,2).map({ EVAL q[$n = 3] }).join("-") } }; say M78::f(); say M78::f()»,
    "3-3\n3-3\n";
shows Q«module M79 { my $n = 1; our sub f { (1,2).map({ EVAL q[$n++] }).join("-") } }; say M79::f(); say M79::f()»,
    "1-2\n3-4\n";
shows Q«module M80 { my $n = 1; our sub f { (1,2).map({ EVAL q[$n] }).join("-") } }; say M80::f()»,
    "1-1\n";
shows Q«module M81 { my $n = 1; our sub f { (1,2).grep({ EVAL q[$n] }).join("-") } }; say M81::f()»,
    "1-2\n";
shows Q«module M82 { our $n = 1; our sub f { (1,2).map({ EVAL q[$n] }).join("-") } }; say M82::f()»,
    "1-1\n";
shows Q«module M83 { my $n = 1; our sub f { (1,2).map({ EVAL q[$n + $_] }).join("-") } }; say M83::f()»,
    "2-3\n";
shows Q«module M84 { my $n = 1; our sub f { (1,2).map(-> $a { EVAL q[$n + $a] }).join("-") } }; say M84::f()»,
    "2-3\n";
shows Q«class C85 { { my $n = 1; method f { if 1 { my $n = 4 }; $n++ }; method g { $n } } }; say C85.f, C85.f, C85.g»,
    "123\n";
shows Q«class C86 { { our $n = 1; method f { if 1 { my $n = 4 }; $n++ }; method g { $n } } }; say C86.f, C86.f, C86.g»,
    "123\n";
shows Q«class C87 { { my @n = 1; method f { if 1 { my @n = 4, 5 }; @n.push(2); +@n } } }; say C87.f, C87.f»,
    "23\n";
shows Q«class C88 { { my $n = 1; method f { given 3 { my $n = 4 }; $n } } }; say C88.f»,
    "1\n";
shows Q«class C89 { { my $n = 1; method f { if 1 { my $n = 4 } else { $n = 3 }; $n } } }; say C89.f»,
    "1\n";
