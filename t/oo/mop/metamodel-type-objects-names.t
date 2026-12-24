use Test;

plan 11;

# Rakudo's metamodel classes and metaroles are named `Metamodel::X`. Up to
# 2026.11 they reported `Perl6::Metamodel::X`, a name never usable in source.
is Metamodel::ClassHOW.^name, 'Metamodel::ClassHOW', '^name of a HOW class';
is Metamodel::ClassHOW.raku, 'Metamodel::ClassHOW', '.raku of a HOW class';
is Metamodel::ClassHOW.gist, '(ClassHOW)', '.gist keeps the short name';
is Metamodel::Naming.^name, 'Metamodel::Naming', '^name of a metarole';
is Metamodel::Primitives.^name, 'Metamodel::Primitives', '^name of Primitives';
is class { }.HOW.^name, 'Metamodel::ClassHOW', '^name of a class HOW instance';
is (class { }).HOW.gist, 'Metamodel::ClassHOW.new', '.gist of a class HOW instance';
is (class { }).HOW.archetypes.^name, 'Metamodel::Archetypes', '^name of an archetypes';
throws-like { Int.HOW.no-such-metamethod }, X::Method::NotFound,
    message => /"'Metamodel::ClassHOW'"/,
    'a missing metamethod names the HOW class';
ok (class { }).HOW.WHAT === Metamodel::ClassHOW, 'the HOW class is the type object source names';
nok ::('Perl6::Metamodel::ClassHOW').defined, 'the old name resolves to nothing';
