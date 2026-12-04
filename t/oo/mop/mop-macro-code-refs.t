use Test;

# ADR-20164: `&WHAT`, `&DEFINITE`, ... are real `Sub`s compiled from the
# rakudo setting's declaration `sub NAME(Mu \x) { x.NAME }`, however the
# `&name` is reached. Checked against rakudo 2026.11.

plan 12;

for <WHAT HOW WHO WHICH WHERE DEFINITE REPR> -> $name {
    my $sub = ::("&$name");
    ok $sub ~~ Sub && $sub.name eq $name && $sub.signature.raku eq ':(Mu \x)',
        "&$name is a Sub named $name with signature (Mu \\x)";
}

is-deeply (1, Int).map(&DEFINITE).List, (True, False), '&DEFINITE as a map callable';
class C { method WHICH { "custom" } }
is &WHICH(C.new), 'custom', "&WHICH reaches a class's own WHICH";
is CORE::<&REPR>(1), 'P6opaque', 'CORE::<&REPR> is callable';
is CORE::<&DEFINITE>.signature.raku, ':(Mu \x)', '... and is the same Sub';
dies-ok { &DEFINITE() }, 'calling it with no argument fails to bind';
