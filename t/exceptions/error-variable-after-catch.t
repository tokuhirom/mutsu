use Test;
use MONKEY-SEE-NO-EVAL;

# `$!` after a CATCH that handled or resumed an exception thrown in a routine below.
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

shows Q«sub r(&c) { try { c(); CATCH { default { } } }; say $!.^name }; r { die "a" }»,
    "X::AdHoc\n";
shows Q«sub r(&c) { try { c(); CATCH { default { } } }; say $!.^name }; r { die "a"; CATCH { when 5 { } } }»,
    "X::AdHoc\n";
shows Q«try { die "a"; CATCH { default { } } }; say $!.^name»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; try { f(); CATCH { default { } } }; say $!.^name»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { f(); CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub r { try { die "a"; CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; { f(); CATCH { default { } } }; say $!.^name»,
    "X::AdHoc\n";
shows Q«{ die "a"; CATCH { default { } } }; say $!.^name»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { { f(); CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub r { { die "a"; CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { f(); CATCH { when X::AdHoc { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { f(); CATCH { when 5 { } } }; say $!.^name }; r»,
    "ERR a";
shows Q«sub f { die "a" }; try { f(); CATCH { default { say $!.^name } } }; say $!.^name»,
    "Nil\nX::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { f(); CATCH { default { say $!.^name } } }; say $!.^name }; r»,
    "Nil\nX::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { f(); CATCH { default { .resume } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { f(); CATCH { default { } } }; try { 5 }; say $!.^name }; r»,
    "Nil\n";
shows Q«sub f { die "a" }; sub r { try { f(); CATCH { default { } } }; try { 5; CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { try { f(); CATCH { default { } } }; say $!.^name }; say $!.^name }; r»,
    "X::AdHoc\nNil\n";
shows Q«class C { method m { die "x" } }; class D { method r { try { C.m; CATCH { default { } } }; say $!.message } }; D.r»,
    "x\n";
shows Q«sub r(&c) { my $v = try { c(); CATCH { default { 7 } } }; say $v.raku; say $!.message }; r { die "a" }»,
    "Any\na\n";
shows Q«sub r(&c) { try { c(); CATCH { default { die "b" } } }; say $!.message }; r { die "a" }»,
    "ERR b";
shows Q«sub r(&c) { try { c(); CATCH { default { } } }; say $!.defined }; r { die "a" }; say $!.defined»,
    "True\nFalse\n";
shows Q«sub r(&c) { for 1..2 { try { c($_); CATCH { default { } } }; say $!.?message } }; r { die "a" if $_ == 1 }»,
    "a\na\n";
shows Q«sub r(&c) { c(); CATCH { default { say $!.message } } }; r { die "a" }; say $!.defined»,
    "Nil\nFalse\n";
shows Q«sub r(&c) { try c(); say $!.message }; r { die "a" }»,
    "a\n";
shows Q«sub f { die "a" }; my $x = do { try { f(); CATCH { default { } } }; $!.message }; say $x»,
    "a\n";
shows Q«sub f { die "a" }; my &b = { try { f(); CATCH { default { } } }; $!.message }; say b()»,
    "a\n";
shows Q«sub f { die "a" }; sub r { try { f(); CATCH { default { } } }; my &c = { $!.^name }; say c() }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a"; say $!.^name; 5 }; sub r { try { say f(); say $!.^name; CATCH { default { .resume } } }; say $!.^name }; r»,
    "Nil\n5\nX::AdHoc\nX::AdHoc\n";
shows Q«sub f { die "a"; 5 }; sub r { f(); say $!.^name; CATCH { default { .resume } } }; r; say $!.^name»,
    "X::AdHoc\nNil\n";
shows Q«sub f { die "a"; 5 }; f(); say $!.^name; CATCH { default { .resume } }»,
    "X::AdHoc\n";
shows Q«sub g { die "a"; 5 }; sub f { g(); say $!.^name }; try { f(); CATCH { default { .resume } } }; say $!.^name»,
    "Nil\nX::AdHoc\n";
shows Q«sub f { die $++ }; sub r { try { f(); f(); CATCH { default { .resume } } }; say $!.message }; r»,
    "1\n";
shows Q«sub f { die "a" }; sub r { for 1..2 { f(); CATCH { default { next } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { for 1..2 { try { f(); CATCH { default { next } } }; say 5 }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { for 1..2 { f(); CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { f(); CATCH { default { say $!.^name; return 5 } } }; say r; say $!.^name»,
    "Nil\n5\nNil\n";
shows Q«sub f { die "a" }; sub r { if 1 { f(); CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { (1,2).map({ f(); CATCH { default { } } }).eager; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { try { f(); CATCH { when 5 { } } }; CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { { f(); CATCH { default { } } }; say $!.^name; CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\nX::AdHoc\n";
shows Q«sub f { die "a" }; my $e; sub r { try { f(); CATCH { default { $e = $_ } } }; say $! === $e }; r»,
    "True\n";
shows Q«sub f { die "a" }; my $l = gather { try { f(); CATCH { default { take 3 } } }; take $!.^name }; say $l.List»,
    "(3 X::AdHoc)\n";
shows Q«sub f { die "a" }; my $p = start { try { f(); CATCH { default { } } }; $!.^name }; say await $p; say $!.^name»,
    "X::AdHoc\nNil\n";
shows Q«sub f { die "a" }; sub r { with 5 { f(); CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\n";
shows Q«sub f { die "a" }; sub r { try { f(); LEAVE { say $!.^name }; CATCH { default { } } }; say $!.^name }; r»,
    "X::AdHoc\nX::AdHoc\n";
shows Q«sub f { state $n = 5; $n++; die $n; 1 }; sub r { try { f(); f(); CATCH { default { say .message; .resume } } }; say $!.message }; r»,
    "6\n7\n7\n";
shows Q«sub f { die $++; 1 }; sub r { try { f(); f(); CATCH { default { .resume } } }; say $!.message }; r»,
    "1\n";
shows Q«sub f { my $v = $++; die $v; 1 }; sub r { try { f(); f(); CATCH { default { .resume } } }; say $!.message }; r»,
    "1\n";
shows Q«sub f { die 1; 1 }; sub r { try { f(); CATCH { default { .resume } } }; say $!.message; try { die 2 }; say $!.message; try { f(); CATCH { default { .resume } } }; say $!.message }; r»,
    "1\n2\n1\n";
shows Q«sub a { EVAL q[die 'e']; say $!.^name; CATCH { default { .resume } } }; a;»,
    "X::AdHoc\n";
shows Q«sub c { my @l = (1,2).map({ die 'm' if $_ == 1; $_ }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub k { 'abc' ~~ / . { die 'rx' } /; say $!.^name; CATCH { default { .resume } } }; k;»,
    "X::AdHoc\n";
shows Q«sub a { EVAL q[die 'e'; say $!.^name]; CATCH { default { .resume } } }; a;»,
    "X::AdHoc\n";
shows Q«sub c { my @l = (1,2).map({ die 'm' if $_ == 1; say $!.^name; $_ }); CATCH { default { .resume } } }; c;»,
    "X::AdHoc\nX::AdHoc\n";
shows Q«sub c { my @l = (1,2).grep({ die 'm' if $_ == 1; $_ }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my $x = (1,2).first({ die 'm' if $_ == 1; $_ }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub a { try { EVAL q[die 'e']; say $!.^name; CATCH { default { .resume } } }; say $!.^name }; a;»,
    "X::AdHoc\nX::AdHoc\n";
shows Q«sub a { for 1 { EVAL q[die 'e']; say $!.^name; CATCH { default { .resume } } }; say $!.^name }; a;»,
    "X::AdHoc\nX::AdHoc\n";
shows Q«sub a { my $e = EVAL q[die 'e'; 5]; say $e; say $!.message; CATCH { default { .resume } } }; a;»,
    "5\ne\n";
