use v6;
use Test;

# ADR-20414 B1 (#20166): a package's `our $x` is a stash entry that exists
# once its declaration is parsed. A BEGIN after the package reaches it as
# `$Pkg::x` (or `@Pkg::a`, `%Pkg::h`) in its static state, and runs when the
# parse reaches it. The package's declaration adopts what the BEGIN left
# there, unless it has an initializer of its own. Every expectation is what
# rakudo prints.

plan 13;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('module A1 { our $t }; BEGIN say "parse " ~ $A1::t.raku; 1 +;'), "parse Any\n",
    'a BEGIN that reads a package scalar runs at parse time';
is run-code('module A2 { our @a }; BEGIN say "parse " ~ @A2::a.raku; 1 +;'), "parse []\n",
    'it sees an `our` array as an empty Array';
is run-code('module A3 { our %h }; BEGIN say "parse " ~ %A3::h.raku; 1 +;'), "parse \{}\n",
    'and an `our` hash as an empty Hash';

class C1 { our $tag = 9 }
my $seen;
BEGIN $seen = $C1::tag.defined;
is $seen, False, 'the initializer has not run at BEGIN time';
is $C1::tag, 9, 'it runs with the unit';

module M1 { our @a; our sub elems-of { @a.elems } }
BEGIN @M1::a.push(1);
BEGIN @M1::a.push(2);
is @M1::a, [1, 2], 'a later BEGIN starts from what an earlier one pushed';
is M1::elems-of(), 2, 'the package body reads the same array';

module M2 { our %h }
BEGIN %M2::h<k> = 'v';
is %M2::h, { k => 'v' }, 'a BEGIN writes an element of a package hash';

class C2 { our $t; method get { $t } }
BEGIN $C2::t = 4;
is C2.get, 4, 'the declaration without an initializer adopts what the BEGIN stored';

class C3 { our @a = 1, 2 }
BEGIN @C3::a.push(3);
is @C3::a, [1, 2], 'an initializer replaces what the BEGIN stored';

grammar G1 { our $t; token TOP { x } }
BEGIN $G1::t = 3;
is $G1::t, 3, 'a grammar body declares its package variables too';

class C4 { our Int $t }
my $typed;
BEGIN $typed = $C4::t.raku;
is $typed, 'Int', 'a typed one starts as its type object';

is EVAL(q[module E1 { our @a }; BEGIN @E1::a.push(5); @E1::a]), [5],
    'an EVAL unit reaches the package variables it declared';

# vim: expandtab shiftwidth=4
