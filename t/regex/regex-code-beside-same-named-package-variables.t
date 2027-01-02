use Test;
use MONKEY-SEE-NO-EVAL;

# The code in a regex literal or a my token of a routine uses the variable of the routine, or of a block in it, and not the same-named one of the package around it (#26155).
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 60;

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

shows Q«class C1 { my $n = 62; our sub f { { my $n = 97; "x" ~~ m/x { $n = 82 }/; say $n }; say $n } }; C1::f()»,
    "82\n62\n";
shows Q«module C2 { my $n = 62; our sub f { { my $n = 97; "x" ~~ m/x { $n = 82 }/; say $n }; say $n } }; C2::f()»,
    "82\n62\n";
shows Q«class C3 { my $n = 62; method f { { my $n = 97; "x" ~~ m/x { $n = 82 }/; say $n }; say $n } }; C3.f»,
    "82\n62\n";
shows Q«class C4 { my $n = 62; our sub f { { my $n = 97; my token t { x { $n = 82 } }; "x" ~~ /<t>/; say $n }; say $n } }; C4::f()»,
    "82\n62\n";
shows Q«module C5 { my $n = 62; our sub f { { my $n = 97; my token t { x { $n = 82 } }; "x" ~~ /<t>/; say $n }; say $n } }; C5::f()»,
    "82\n62\n";
shows Q«role C6 { my $n = 62; method f { { my $n = 97; "x" ~~ m/x { $n = 82 }/; say $n }; say $n } }; C6.f»,
    "82\n62\n";
shows Q«class C7 { my $n = 62; our sub f { { my $n = 97; say so "x" ~~ m/x <?{ $n == 97 }>/ }; say $n } }; C7::f()»,
    "True\n62\n";
shows Q«class C8 { my $n = 62; our sub f { my $n = 97; "x" ~~ m/x { $n = 82 }/; say $n } }; C8::f()»,
    "82\n";
shows Q«class C9 { my $n = 62; our sub f { for 1 { my $n = 97; "x" ~~ m/x { $n = 82 }/; say $n }; say $n } }; C9::f()»,
    "82\n62\n";
shows Q«class C10 { my $n = 62; our sub f { if 1 { my $n = 97; my regex t { x { $n = 82 } }; "x" ~~ /<t>/; say $n }; say $n } }; C10::f()»,
    "82\n62\n";
shows Q«class C11 { my $n = 62; our sub f { { my $n = 97; "x" ~~ m/x { $n = 82 }/; say $n }; $n } }; say C11::f()»,
    "82\n62\n";
shows Q«class C12 { my $n = 1; method f { my $n = 2; my token t { x { say $n } }; "x" ~~ /<t>/ } }; C12.f»,
    "2\n";
shows Q«class C13 { my $n = 1; method f { my $n = 2; my token t { x { say $n } }; "x" ~~ /<&t>/ } }; C13.f»,
    "2\n";
shows Q«class C14 { my $n = 1; method f { my $n = 2; my token t { x { $n = 3 } }; "x" ~~ /<t>/; say $n } }; C14.f»,
    "3\n";
shows Q«class C15 { my $n = 1; method f($n) { "x" ~~ m/x { say $n }/ } }; C15.f(5)»,
    "5\n";
shows Q«class C16 { my $n = 1; method f($n is copy) { "x" ~~ m/x { $n = 3 }/; say $n; say $n } }; C16.f(5)»,
    "3\n3\n";
shows Q«class C17 { our $n = 1; method f { my $n = 2; "x" ~~ m/x { $n = 3 }/; say $n, $C17::n } }; C17.f»,
    "31\n";
shows Q«class C18 { our $n = 1; method f { my $n = 2; my token t { x { $n = 3 } }; "x" ~~ /<t>/; say $n, $C18::n } }; C18.f»,
    "31\n";
shows Q«class C19 { my $n = 1; method f { my $n = 2; $_ = "x"; m/x { $n = 3 }/; say $n } }; C19.f»,
    "3\n";
shows Q«class C20 { my $n = 1; method f { my $n = 2; $_ = "x"; if m/x { $n = 3 }/ { say $n } } }; C20.f»,
    "3\n";
shows Q«class C21 { my $n = 1; method f { my $n = 2; given "x" { when m/x { $n = 3 }/ { say $n } } } }; C21.f»,
    "3\n";
shows Q«class C22 { my $n = 1; method f { my $n = 2; "xx" ~~ m:g/x { $n++ }/; say $n } }; C22.f»,
    "4\n";
shows Q«class C23 { my $n = 1; method f { my $n = 2; "x" ~~ m:i/x { $n++ }/; say $n } }; C23.f»,
    "3\n";
shows Q«class C24 { my $n = 1; method f { my $n = 2; say so "x" ~~ m/x <!{ $n == 1 }>/ } }; C24.f»,
    "True\n";
shows Q«class C25 { my $n = 1; method f { my $n = 2; "x" ~~ m/x { my $k = $n; $n = $k + 5 }/; say $n } }; C25.f»,
    "7\n";
shows Q«class C26 { my $n = 1; method f { my $n = 2; my $c = { "x" ~~ m/x { $n = 9 }/ }; $c(); say $n } }; C26.f»,
    "9\n";
shows Q«class C27 { my $n = 1; method f { my $n = 2; (1,2).map({ "x" ~~ m/x { $n++ }/ }).eager; say $n } }; C27.f»,
    "4\n";
shows Q«class C28 { my $n = 1; method g { $n }; method f { my $n = 2; sub h { "x" ~~ m/x { $n++ }/ }; h; h; say $n; say C28.g } }; C28.f»,
    "4\n1\n";
shows Q«class C29 { my $n = 1; method f { my $n = 2; "x" ~~ m/(x) { $n = $0.Str }/; say $n } }; C29.f»,
    "x\n";
shows Q«class C30 { my %n = a => 1; method f { my %n; "x" ~~ m/x { %n<k> = 9 }/; say %n } }; C30.f»,
    "\{k => 9}\n";
shows Q«class C31 { my @n = 1; method f { my @n; "x" ~~ m/x { @n.push(9) }/; say @n } }; C31.f»,
    "[9]\n";
shows Q«class C32 { my $n = 1; method f { my $n = 2; my rule t { x { $n = 3 } }; "x" ~~ / <t> /; say $n } }; C32.f»,
    "3\n";
shows Q«class C33 { my $n = 1; method f { my $n = 2; ("x" ~~ m/x { $n = 3 }/) && say $n; say $n } }; C33.f; C33.f»,
    "3\n3\n3\n3\n";
shows Q«class C34 { our $n = 1; method f { my $n = 2; "x" ~~ /x { $n = 3 }/; say $n, $C34::n } }; C34.f»,
    "31\n";
shows Q«module C35 { our $n = 1; our sub f { my $n = 2; "x" ~~ /x { $n = 3 }/; say $n, $C35::n } }; C35::f»,
    "31\n";
shows Q«class C36 { our $n = 1; method f { my $n = 2; EVAL q[$n = 3]; say $n, $C36::n } }; C36.f»,
    "31\n";
shows Q«class C37 { our $n = 1; method f { my $n = 2; my $s = "x"; $s ~~ s/x { $n = 3 }/y/; say $n, $C37::n } }; C37.f»,
    "31\n";
shows Q«class C38 { my $n = 1; method f { my $n = 2; for 1,2 { "x" ~~ m/x { $n++ }/ }; say $n } }; C38.f»,
    "4\n";
shows Q«class C39 { my $n = 1; method f { my $n = 2; (1,2).grep({ "x" ~~ m/x { $n++ }/ }).eager; say $n } }; C39.f»,
    "4\n";
shows Q«class C40 { my $n = 1; method f { my $n = 2; (1,2).map({ EVAL q["x" ~~ m/x { $n++ }/] }).eager; say $n } }; C40.f»,
    "4\n";
shows Q«class C41 { my $n = 1; method f { my $n = 2; (1,2).map({ my $n = 5; "x" ~~ m/x { $n++ }/; say $n }).eager; say $n } }; C41.f»,
    "6\n6\n2\n";
shows Q«class C42 { my $n = 1; method f { my $n = 2; (1,2).map(-> $q { my token t { x { $n++ } }; "x" ~~ /<t>/; }).eager; say $n } }; C42.f»,
    "4\n";
shows Q«class C43 { my $n = 1; method f { my $n = 2; my token u { <!> }; my token t { x { $n++ } <u>? { $n++ } }; "x" ~~ /<t>/; say $n } }; C43.f»,
    "4\n";
shows Q«class C44 { my $n = 1; method g { $n }; my token u { x { $n = 7 } }; method f { my $n = 2; my token t { { $n++ } <u> { $n++ } }; "x" ~~ /<t>/; say $n; say C44.g } }; C44.f»,
    "4\n7\n";
shows Q«class C45 { my $n = 1; method f { my $n = 2; my token t { x { $n++ } }; my sub h { "x" ~~ /<t>/ }; h; h; say $n } }; C45.f»,
    "4\n";
shows Q«class C46 { my $n = 1; method g { $n }; method f($m) { my $n = $m; "x" ~~ m/x { $n++; C46.f($m-1) if $m > 1 }/; say $n } }; C46.f(3); say C46.g»,
    "2\n3\n4\n1\n";
shows Q«grammar G47 { my $n = 1; token TOP { { $n++ } x { say $n } }; method f { my $n = 20; "x" ~~ m/x { $n++ }/; G47.parse("x"); say $n } }; G47.f»,
    "2\n21\n";
shows Q«class C48 { my $n = 1; method f { my $n = 2; (gather { "x" ~~ m/x { $n++; take $n }/ }).say; say $n } }; C48.f»,
    "(3)\n3\n";
shows Q«my $n = 9; class C49 { my $n = 1; method f { my $n = 2; start { "x" ~~ m/x { $n++ }/ }.result; say $n } }; C49.f; say $n»,
    "3\n9\n";
shows Q«class C50 { our $n = 1; method f { my $n = 2; EVAL q[$n = 3; 1]; say $n, $C50::n } }; C50.f»,
    "31\n";
shows Q«class C51 { our $n = 1; method f { my $n = 2; EVAL q[{ $n = 3 }()]; say $n, $C51::n } }; C51.f»,
    "31\n";
shows Q«class C52 { my $n = 1; method f { my $n = 2; my $c = { my token t { x { $n++ } }; "x" ~~ /<t>/ }; $c(); $c(); say $n } }; C52.f»,
    "4\n";
shows Q«class C53 { my $n = 1; method f { my $n = 2; my $c = { my token t { x { $n++ } }; "x" ~~ &t }; $c(); $c(); say $n } }; C53.f»,
    "4\n";
shows Q«class C54 { my $n = 1; method f { my $n = 2; my sub g { my token t { x { $n++ } }; "x" ~~ /<t>/ }; g; g; say $n } }; C54.f»,
    "4\n";
shows Q«class C55 { my $n = "a"; method f { my $n = "b"; my $c = { my token t { . { say $n } }; "b" ~~ &t; "b" ~~ /<t>/ }; $c() } }; C55.f»,
    "b\nb\n";
shows Q«class C56 { my $n = "a"; method f { my $n = "b"; my $c = { say $n; my token t { . { say $n } }; "b" ~~ &t; "b" ~~ /<t>/ }; $c() } }; C56.f»,
    "b\nb\nb\n";
shows Q«class C57 { my $n = 1; method f { my $n = 2; my $p = 1; "xx" ~~ m:pos($p)/x { $n++ }/; say $n } }; C57.f»,
    "3\n";
shows Q«class C58 { my $n = 1; method f { my $n = 2; "xx" ~~ m:2nd/x { $n++ }/; say $n } }; C58.f»,
    "4\n";
shows Q«class C59 { my $n = 1; method f { my $n = 2; my token t { x { $n++ } }; my token u { <t> { $n++ } }; "x" ~~ /<u>/; say $n } }; C59.f»,
    "4\n";
shows Q«class C60 { my $n = 1; method f { my $n = 2; my regex t { x { $n++ } }; for ^3 { "x" ~~ m/<t>/ }; say $n } }; C60.f»,
    "5\n";
