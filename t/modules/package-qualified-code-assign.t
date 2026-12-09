use Test;

# `&Pkg::name = ...` stores a code object in the package stash, wherever it
# runs: in a routine, in a closure, or as a call argument. The entry outlives
# the frame that wrote it, so a later `Pkg::name()` call or `&Pkg::name` read
# finds it (#20580; Acme::Polyglot::Levenshtein::Damerau installs its routine
# this way from inside a string interpolation).

plan 9;

sub g { &Za::f = sub { 3 } }
g();
is Za::f(), 3, 'assigned in a routine, called by its qualified name';
my $x = &Za::f;
ok $x.defined, 'and read as &Pkg::name';

-> { &GLOBAL::Zb::f = sub { 4 } }();
is Zb::f(), 4, 'a GLOBAL:: spelling assigned in a closure';
ok &Zb::f.defined, 'names the same entry as the bare package';

sub id($v) { $v }
is id(&Zc::f = sub { 5 }).(), 5, 'an assignment as a call argument yields the code';
is Zc::f(), 5, 'and stores it in the stash';

my &local;
is id(&local = sub { 6 }).(), 6, 'a lexical code variable assigned as a call argument';
is local(), 6, 'keeps the assigned code';

package Zd {
    "{ gist(&GLOBAL::Zd::dld = &dld) }";
    sub dld(*@_) { 7 }
}
is Zd::dld(), 7, 'the Acme spelling: an assignment inside a string interpolation';
