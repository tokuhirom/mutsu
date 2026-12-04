use Test;

# `&EVAL` is a code object with rakudo's signature (ADR-20164, #20164).
# Called through it, `EVAL` evaluates in its caller's lexical scope, as a
# direct `EVAL` call does, unless it is given a `:context`.

plan 12;

my $x = 5;

is &EVAL.gist, '&EVAL', '&EVAL is a code object';
isa-ok &EVAL, Sub, 'a Sub';
is &EVAL.name, 'EVAL', 'named EVAL';
is &EVAL.signature.gist,
    '($code is copy where { ... }, Str(Any) :$lang is copy = "Raku", PseudoStash :context($ctx), Str(Any) :$filename = Str, Bool(Any) :$check, *%_)',
    "with rakudo's signature";
is &EVAL('1 + 2'), 3, '&EVAL(...) evaluates';

my &e = &EVAL;
is e('$x'), 5, "a call through the code ref sees the caller's lexicals";
sub inner { my $y = 7; my &keep = { $y }; e(q{$y}) }
is inner(), 7, 'the caller is the frame that calls it';
is-deeply ('1 + 1', '2 * 3').map(&EVAL).List, (2, 6), 'it maps';
is e('$x', context => MY::), 5, 'an explicit :context is used';
nok &EVAL('$x', :check).defined, ':check only compiles';
is &EVAL('41 + 1', :lang<Raku>), 42, ':lang is accepted';
is CORE::<&EVAL>.name, 'EVAL', 'CORE:: has it';
