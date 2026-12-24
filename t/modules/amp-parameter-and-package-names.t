use Test;

# A `&name` parameter over an imported sub, the names of packages, and `temp` on
# package variables (#23665).

plan 33;

use lib "t/lib";
use ShowExporter;

sub with-one(&s) { s(1) }

# --- &name in a .map block
{
    sub of(&show) { (1,).map({ with-one(&show) }).List }
    is-deeply of({ "own $_" }), ('own 1',), 'a &name parameter hides an imported sub in .map';
    sub first-of(&show) { (1,).grep({ with-one(&show) eq 'own 1' }).List }
    is-deeply first-of({ "own $_" }), (1,), '... and in .grep';
    my &show = { "mine $_" };
    is-deeply (1,).map({ with-one(&show) }).List, ('mine 1',), 'so does a my &name';
}
is-deeply (1,).map({ with-one(&show) }).List, ('imported 1',), 'outside it is the imported one';

# --- .WHO of a lexical type
{
    my class Foo { }
    is Foo.WHO.Str, 'Foo', '.WHO.Str of a my class';
    is Foo.WHO.gist, 'Foo', '.WHO.gist';
    is Foo.new.WHO.Str, 'Foo', '... of an object of it';
    my role Bar { }
    is Bar.WHO.Str, 'Bar', '... of a my role';
}

# --- unit in the block of a package
for <module class grammar role> -> $kind {
    throws-like "module A \{ unit $kind B$kind; 1 \}", X::UnitScope::TooLate, "unit $kind in a module block";
}

# --- the packages a long name makes
is EVAL(q[role O1::M { }; O1.gist]), '(O1)', 'role O1::M makes O1';
is EVAL(q[subset O2::M of Int; O2.gist]), '(O2)', 'so does a subset';
is EVAL(q[my class O3::M { }; O3.^name]), 'O3', 'and a my class';
is EVAL(q[my role O4::M { }; O4.^name]), 'O4', 'and a my role';
{
    my @names = (^4).map: { EVAL q[my class Again::Named { }; Again::Named.^name] };
    is-deeply @names, ['Again::Named' xx 4], 'a long name can be declared by one EVAL after another';
}

# --- temp and let on package variables
{
    my module M { our $s = 1; our @a = 1, 2; our %h = :1a }
    { temp $M::s = 5; is $M::s, 5, 'temp on a variable of a my module' }
    is $M::s, 1, '... is undone';
    { temp $M::s; ++$M::s }
    is $M::s, 1, '... also after ++';
    { temp @M::a = 7, 8, 9; is-deeply @M::a, [7, 8, 9], 'temp on its array' }
    is-deeply @M::a, [1, 2], '... is undone';
    { temp %M::h = :2b }
    is-deeply %M::h, { :1a }, 'and on its hash';
    { let $M::s = 5; Nil }
    is $M::s, 1, 'let on its variable is undone when the block gives Nil';
    { let $M::s = 5; 1 }
    is $M::s, 5, '... and kept otherwise';
}
{
    our @list = 1, 2;
    { temp @list = 3 }
    is-deeply @list, [1, 2], 'temp on an our array';
}

# --- a package block of an EVAL assigns the caller's variables
{
    my $got;
    EVAL q[module P1 { $got = 5 }];
    is $got, 5, 'a module block in an EVAL assigns a variable of the caller';
    EVAL q[module P2 { sub foo { 42 }; BEGIN $got = foo() }];
    is $got, 42, '... also in a BEGIN';
    my @got;
    EVAL q[package P3 { { @got = 1, 2 } }];
    is-deeply @got, [1, 2], '... an array, in a nested block';
    is EVAL(q[module P4 { our $got = 7; $got = 8 }; $P4::got]), 8, 'its own our variable is its own';
    is $got, 42, '... and not the variable of the caller';
    is EVAL(q[package P5 { { our $in = 38 }; $OUR::in }; $P5::in]), 38,
        'an our variable of a nested block is a variable of the package';
    is EVAL(q[package P6 { if 1 { our $in = 39 }; }; $P6::in]), 39, '... also in a branch';
}
