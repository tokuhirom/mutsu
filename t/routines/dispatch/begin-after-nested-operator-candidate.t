use Test;

# An operator `multi` a block or a routine declares is lexical to it: it is
# no BEGIN-time prologue effect, so a later `BEGIN` still runs at parse time.
# A class that scope declares after the candidate is not composed at parse
# time: its methods use the scope's operator, as on rakudo (#20885).

plan 6;

{
    multi sub infix:<->(Int:D $l, 1) { 100 }
    class R { has $.v = 5; method m($w) { $!v - $w } }
    is R.new.m(1), 100, "a class's method uses its block's operator candidate";
}

sub with-class {
    multi sub infix:<*>(Int:D $l, 2) { 300 }
    my class T { has $.v = 5; method m($w) { $!v * $w } }
    T.new.m(2)
}
is with-class(), 300, "a lexical class's method uses its routine's operator candidate";

{
    sub infix:<+>(Int:D $l, 1) { 200 }
    class S { has $.v = 5; method m($w) { $!v + $w } }
    is S.new.m(1), 200, "a class's method uses its block's plain operator sub";
}

is 5 - 1, 4, 'the core operator outside the block';

# `MUTSU_TRACE=begin` would name a BEGIN kept in the prologue.
my $code = q:to/CODE/;
    my $s;
    sub f { multi sub infix:<->(Int:D $l, 1) { 100 }; 7 - 1 }
    BEGIN $s = 'parse';
    say $s, ' ', f();
    CODE
my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :env(%*ENV, MUTSU_TRACE => 'begin');
is $proc.out.slurp(:close), "parse 100\n", 'the later BEGIN ran';
nok $proc.err.slurp(:close).contains('kept in the prologue'),
    'a nested operator candidate keeps no later BEGIN in the prologue';
