use Test;

# `::?CLASS::D: $x` is the pseudo-type followed by a type capture `::D`, not a
# definedness smiley; rakudo reads it as `:(::D ::?CLASS $: $x)`
# (Getopt::Advance, Getopt::Kinoko via the REA-only ecosystem sweep).

plan 3;

class C {
    method from(::?CLASS::D: $x) { D.^name ~ ':' ~ self.DEFINITE ~ ':' ~ $x }
}

is C.new.from(1), 'C:True:1', 'instance invocant';
is C.from(2), 'C:False:2', 'type-object invocant is accepted too';

class E {
    method m(::?CLASS::D: Str:D $s is copy) of ::?CLASS { $s = 'y'; self }
}
isa-ok E.new.m('x'), E, 'with an `of` return type and a traited parameter';
