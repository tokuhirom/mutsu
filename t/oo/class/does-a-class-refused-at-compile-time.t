use Test;

# `does` takes a role: naming a class there is refused before the program runs.

plan 17;

my @refused =
    'my class B does Cool { }', 'my class B does List { }', 'my class B does Failure { }',
    'my class B does Lock { }', 'my class B does X::AdHoc { }', 'my role B does Set { }',
    'my class B { also does Pair }', 'my class A { }; my class B does A { }',
    'my class A { }; my role B does A { }', 'my class A { }; my role B { also does A }';
for @refused -> $code {
    my $ran = False;
    my $*RAN = sub { $ran = True };
    throws-like "\$*RAN(); $code", X::Composition::NotComposable, "$code is refused";
    LAST nok $ran, 'the last one did not start';
}

lives-ok { EVAL 'my class B does Iterable does Positional { }' }, 'core roles';
lives-ok { EVAL 'my class B does X::OS { }' }, 'an exception role';
is EVAL('my role R { method r { 1 } }; my class A { }; my class B does R is A { }; B.r'), 1,
    'a role beside a parent class';
is EVAL('my role Cool { method z { 5 } }; my class B does Cool { }; B.z'), 5,
    'an own role named like a core class';
is EVAL('my class B { role I { method i { 7 } }; class C does I { } }; B::C.i'), 7,
    'a role nested in a class';
throws-like 'my class B does NoSuch { }', X::InvalidType, 'an unknown name';
