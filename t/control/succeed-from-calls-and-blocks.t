use Test;
use MONKEY-SEE-NO-EVAL;

# A succeed ends the innermost block that has a when, also from a call
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 63;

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

shows Q«say do given 5 { for 1..2 { succeed 7 }; when 6 { } }»,
    "7\n";
shows Q«say do given 5 { try { succeed 7 }; when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { do { succeed 7 }; when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { my &c = { succeed 7 }; c(); when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { (1,2).map({ succeed 7 }).eager; when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { if 1 { succeed 7 }; when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { while 1 { succeed 7 }; when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { loop { succeed 7 }; when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { repeat { succeed 7 } while 1; when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { for 1..2 { succeed 7 }; default { "d" } }»,
    "7\n";
shows Q«given 5 { for 1..2 { say $_; succeed }; when 5 { say "w" } }; say "after"»,
    "1\nafter\n";
shows Q«given 5 { for 1..2 { say $_; succeed } }; say "after"»,
    "1\nERR succeed without when clause";
shows Q«given 5 { succeed 3 }; say "after"»,
    "ERR succeed without when clause";
shows Q«for 1..2 { succeed 7 }; say "after"»,
    "ERR succeed without when clause";
shows Q«sub f { given 5 { for 1..2 { succeed 7 }; when 6 { } } }; say f»,
    "7\n";
shows Q«sub g { succeed 7 }; say do given 5 { g(); when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { for 1..2 { when 1 { "one" }; succeed 7 }; when 5 { "w" } }»,
    "w\n";
shows Q«say do given 5 { given 6 { succeed 7 }; when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { given 6 { when 6 { "x" } }; when 5 { "w" } }»,
    "w\n";
shows Q«say do given 5 { try { succeed 7; CATCH { default { say "c" } } }; when 5 { "w" } }»,
    "7\n";
shows Q«say do given 5 { gather { take 1; succeed 7 }.eager; when 5 { "w" } }»,
    "7\n";
shows Q«say (do for 1..3 { succeed 7 if $_ == 2; when 5 { } })»,
    "(False 7 False)\n";
shows Q«say (do for 1..3 { for 1..2 { succeed 7 }; when 5 { } })»,
    "(7 7 7)\n";
shows Q«for 1..3 { last Nil if $_ == 2; say $_ }»,
    "ERR Calling last(Nil) will never work with any of these multi signatures:";
shows Q«for 1..3 { last 5 if $_ == 2; say $_ }»,
    "ERR Calling last(Int) will never work with any of these multi signatures:";
shows Q«say (do for 1..3 { last 5 if $_ == 2; $_ })»,
    "ERR Calling last(Int) will never work with any of these multi signatures:";
shows Q«for 1..3 { next Nil; say $_ }»,
    "ERR Calling next(Nil) will never work with any of these multi signatures:";
shows Q«for 1..3 { redo Nil if $_ == 5; say $_ }»,
    "ERR Calling redo(Nil) will never work with any of these multi signatures:";
shows Q«for 1..3 { last Int if $_ == 2; say $_ }»,
    "ERR Calling last(Int) will never work with any of these multi signatures:";
shows Q«A: for 1..3 { last A, 5 if $_ == 2; say $_ }»,
    "1\nERR Too many positionals passed; expected 0 or 1 arguments but got 2";
shows Q«for 1..3 { say $_; last "a", "b" }»,
    "ERR Calling last(Str, Str) will never work with signature of the proto (\$?, *\%)";
shows Q«sub f { for 1..2 { succeed 7 }; when 5 { }; 3 }; $_ = 6; say f»,
    "7\n";
shows Q«sub f { for 1..2 { succeed 7 }; when 5 { }; 3 }; for 6 { say f }»,
    "7\n";
shows Q«sub g { succeed 7 }; sub f { g(); default { 4 } }; say f»,
    "7\n";
shows Q«my &c = { g(); default { 4 } }; sub g { succeed 7 }; say c(1)»,
    "7\n";
shows Q«say (1..3).map({ succeed 9 if $_ == 2; when 5 { }; $_ })»,
    "(1 9 3)\n";
shows Q«sub g { succeed 7 }; say (1..3).map({ g() if $_ == 2; when 5 { }; $_ })»,
    "(1 7 3)\n";
shows Q«class A { method m($_) { g(); when 5 { 1 }; 2 } }; sub g { succeed 7 }; say A.m(3)»,
    "7\n";
shows Q«sub g { succeed 7 }; { g(); when 5 { 1 }; say "no" }; say "after"»,
    "after\n";
shows Q«sub g { succeed 7 }; if 1 { g(); when 5 { 1 }; say "no" }; say "after"»,
    "after\n";
shows Q«sub g { succeed 7 }; my $r = do if 1 { g(); when 5 { 1 }; say "no" }; say $r»,
    "7\n";
shows Q«sub g { succeed 7 }; for ^3 { print $_; g(); when 5 { 1 }; say "no" }; say "after"»,
    "012after\n";
shows Q«sub g { succeed 7 }; my $i = 0; while $i++ < 3 { print $i; g(); when 5 { 1 }; say "no" }; say "after"»,
    "123after\n";
shows Q«sub g { succeed 7 }; with 3 { g(); when 5 { 1 }; say "no" }; say "after"»,
    "after\n";
shows Q«sub g { succeed 7 }; say do with 3 { g(); when 5 { 1 }; say "no" }»,
    "7\n";
shows Q«sub g { succeed 7 }; say do given 3 -> $x { g(); when 5 { 1 }; say "no" }»,
    "7\n";
shows Q«sub g { succeed 7 }; given 3 -> $x { g(); when 5 { 1 }; say "no" }; say "after"»,
    "after\n";
shows Q«sub g { succeed 7 }; given 3 { CATCH { default { say "c" } }; g(); when 5 { 1 } }; say "after"»,
    "after\n";
shows Q«sub g { succeed 7 }; say do { g(); when 5 { 1 } }»,
    "7\n";
shows Q«sub g { succeed 7 }; say do { g(); default { 1 } }»,
    "7\n";
shows Q«sub g { succeed 1, 2 }; say do given 1 { g(); default { 1 } }»,
    "(1 2)\n";
shows Q«sub g { succeed 7 }; sub f { given 3 { g(); when 5 { 1 }; say "no" } }; say f()»,
    "7\n";
shows Q«sub g { succeed 7 }; sub f { given 3 { g(); when 5 { 1 }; say "no" }; "x" }; say f()»,
    "x\n";
shows Q«sub g { succeed 7 }; my @a = gather { given 3 { take 1; g(); when 5 { 1 }; say "no" }; take 2 }; say @a»,
    "[1 2]\n";
shows Q«sub g { succeed 7 }; given 5 { start { say 1 }.result; when 4 { }; g(); say "no" }; say "after"»,
    "1\nafter\n";
shows Q«sub g { succeed 7 }; given 5 { try { g() }; say "no"; when 4 { } }; say "after"»,
    "after\n";
shows Q«sub g { succeed 7 }; given 5 { try g(); say "no"; when 4 { } }; say "after"»,
    "after\n";
shows Q«given 5 { my @a = (1,2,3).grep({ succeed 7 }); say @a; when 4 { } }; say "after"»,
    "after\n";
shows Q«given 5 { EVAL 'succeed 7'; say "no"; when 4 { } }; say "after"»,
    "after\n";
shows Q«given 5 { given 6 { succeed 7; when 6 { } }; say "in"; when 4 { } }; say "after"»,
    "in\nafter\n";
shows Q«given 5 { succeed 7 for 1..3; say "no"; when 4 { } }; say "after"»,
    "after\n";
shows Q«given 5 { succeed 7 if 1; say "no"; when 4 { } }; say "after"»,
    "after\n";
shows Q«given 5 { my $x = do { succeed 7 }; say "no"; when 4 { } }; say "after"»,
    "after\n";
