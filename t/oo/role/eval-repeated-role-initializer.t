use Test;

# A routine that runs `EVAL` more than once declares the role again each time,
# and `does R(v)` in a sub of that program names its own role (#24354).

plan 6;

my &by-trait = -> $text {
    EVAL 'my role doc { has $.d };
        multi trait_mod:<is>(Attribute $a, doc, $arg) { $a does doc($arg) };
        my class T { has $.z is doc("' ~ $text ~ '") };
        T.^attributes[0].d'
}
is-deeply <a b c>.map(&by-trait).List, <a b c>, 'a trait that applies a role by name';

my &by-does = -> $text {
    EVAL 'my role doc { has $.d };
        sub mark($arg) { my $o = 5; $o does doc($arg); $o.d };
        mark("' ~ $text ~ '")'
}
is-deeply <a b c>.map(&by-does).List, <a b c>, '`does R(v)` in a sub';

my &by-but = -> $text {
    EVAL 'my role doc { has $.d };
        sub mark($arg) { (5 but doc($arg)).d };
        mark("' ~ $text ~ '")'
}
is-deeply <a b c>.map(&by-but).List, <a b c>, '`but R(v)` in a sub';

sub by-method($text) {
    EVAL 'my role doc { has $.d };
        my class T { method mark($arg) { (5 but doc($arg)).d } };
        T.mark("' ~ $text ~ '")'
}
is-deeply <a b c>.map(&by-method).List, <a b c>, '... and in a method';

# A block pulled by a routine of another package keeps its own (`EVAL` in it
# compiled in the package of that routine).
module Puller { our sub join-all($seq) { $seq.join(' ') } }
is Puller::join-all(<a b>.map({ EVAL '$?PACKAGE.^name' })), 'GLOBAL GLOBAL',
    'an `EVAL` in a `.map` block another package pulls';
is Puller::join-all(<a b>.map({ EVAL 'my class D { }; sub g(D $x) { $x.^name }; g(D)' })), 'D D',
    '... names its own types in signatures';
