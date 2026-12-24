use v6.d;
use Test;

# What composing a role refuses, and how (#23519, #23534).
plan 9;

dies-ok { EVAL 'role R1 { method a { ... } }; class C1 does R1 { method !a { 1 } }' },
    'a private method does not provide a required one';
lives-ok { EVAL 'role R2 { method a { ... } }; class C2 does R2 { method a { 1 }; method !a { 2 } }' },
    'a public one beside it does';
throws-like { EVAL 'role F3 { ... }; class G3 does F3 { }' }, X::Role::Parametric::NoSuchCandidate,
    message => /"variant available for 'F3'" .* 'Cannot resolve caller (G3);'/, 'a stubbed role';
throws-like { EVAL 'role F4[::T] { ... }; class G4 does F4[Int] { }' },
    X::Role::Parametric::NoSuchCandidate, message => /'caller (G4, Int:U);'/, 'a stubbed role with an argument';
throws-like { EVAL 'role R5 does Zork { }' }, X::InvalidType, typename => 'Zork', '`does` of no type';
throws-like { EVAL 'class C6 does Zork { }' }, X::InvalidType, typename => 'Zork', 'in a class';
throws-like { EVAL 'class C7 { also does Zork }' }, X::InvalidType, typename => 'Zork', '`also does`';
throws-like { EVAL 'role R8 is Zork { }' }, X::Inheritance::UnknownParent, parent => 'Zork', '`is` of no type';
dies-ok { EVAL 'role R9 { method a { ... } }; class P9 { method !a { 1 } }; class C9 is P9 does R9 { }' },
    'nor does a private one of the parent';
